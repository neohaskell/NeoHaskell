# Build and release NeoHaskell

Pull requests run the checks selected in [CI](../../.github/workflows/ci.yml). The merge queue verifies the combined tree before it reaches main. The release workflow checks that tree identity before using its build inputs. [Operations](../../.github/workflows/ops.yml) deploys website changes and tests the public installer on a weekly schedule.

| Task | Command from the repository root |
| --- | --- |
| Check release fragments against the base | `sh infra/cicd/release-notes.sh check origin/main` |
| Preview the next version and notes | `sh infra/cicd/release-notes.sh render` |
| Check the dialect | `nix develop --command sh infra/cicd/lint-dialect.sh` |
| Test a packaged CLI against this revision | `sh infra/cicd/smoke-consumer.sh /absolute/path/to/neo "$PWD" "$(git rev-parse HEAD)"` |
| Run helper regression fixtures | `sh infra/cicd/tests.sh` |

## Framework test selection

An ordinary PR runs Cabal suites owned by the changed packages and their reverse dependencies in Cabal's local component plan. Git's tracked Cabal manifests route changes without starting Nix. Cabal's resolved local sources determine ownership. The closest package owns its source files and Nix recipe. Both library dependencies and build tools propagate changes to consumers. A change to a nested test package therefore selects that package directly. The plan includes test-only dependencies such as `nh-contracts-test-kit` and `nh-file-upload-test-kit`.

To inspect the selection locally, use `nix develop .#ci` and run these commands against the base commit and your committed changes.

```sh
cabal build all --enable-tests --dry-run
python3 -B infra/cicd/test_affected_suites.py
python3 infra/cicd/affected_suites.py origin/main --scope-only
```

For `affected`, run `python3 infra/cicd/affected_suites.py origin/main --output /dev/stdout` to build and execute the selected suites. The selector reports `full=true` to the workflow if the plan is incomplete, ownership is ambiguous or a changed package reaches no suite. Changes to package manifests also request full verification so moves and deletions cannot disappear from the current plan. A Markdown-only change selects no framework tests. Changes to shared build inputs, workflows, the starter or testbed scenarios select the full gate. Unknown paths or missing owners fall back to full verification. The merge queue and `run-full-ci` keep all suites and composite checks whenever the framework is selected. The generated consumer still has a separate gate.

## Packaged application tools

Applications returned by `mkNeoProject.package` get their declared runtime tools on a
private `PATH`. For example, an app that depends on `nh-integration-video` through
another library can extract audio without a system FFmpeg installation. With no
runtime tools, the package is the original derivation. The workspace shell also
provides tools for the capabilities it selects.

Raw flake outputs, standalone Cabal builds and `neo run` through the starter's
Haskell.nix project do not use that wrapper. Provide FFmpeg on `PATH` or set
`ffmpegPath` for these entry points.

Run `nix build --impure --no-link --print-out-paths --file nix/tests/video-runtime/default.nix`
to extract audio with an empty ambient `PATH` and check that the packaged `neoctl`
closure excludes FFmpeg.

## Release verification

GitHub builds Linux x86 and ARM packages. The workflow ends when both packages and the frozen release inputs are available. No GitHub job waits for a Mac.

Use an Apple silicon Mac with Nix, Python 3, Rustup, Xcode Command Line Tools and authenticated GitHub CLI access. For publication, install the Cachix CLI and supply a cache write token in `CACHIX_AUTH_TOKEN` locally. The GitHub environment secret stays on GitHub. The maintainer needs permission to upload draft assets and dispatch workflows.

### Rehearse without publishing

1. Apply the `run-full-ci` label to a pull request targeting main. Wait for its CI gate to pass.
2. Push that exact head to a branch under `release-rehearsal/`.
3. On Apple silicon, run `python3 installer/release/finish_macos.py RUN_ID` from a trusted checkout. Use the Release run ID in the workflow summary. The PR CI run ID identifies a different run. The Mac stores verified outputs in `~/Library/Caches/NeoHaskell/macos-release/RUN_ID/`.

### Publish a verified main revision

1. Dispatch [Release](../../.github/workflows/release.yml) on main. Supply the successful merge queue run ID and select `publish` to prepare signed Linux packages. This writes to Cachix and creates a draft. Leave `finish_run` and `mac_sha256` empty.
2. Open the issue assigned to the account in the repository variable `RELEASE_MAINTAINER`. If unset, the workflow assigns the person who dispatched it. The issue contains the revision, the run link, the earliest artifact expiry and the Mac command.
3. On Apple silicon, use the command in the issue before the artifacts expire. Only use `--publish` for the intended release. The Mac verifies the frozen revision, builds the native tools, exercises a generated project and uploads its files to the draft. It starts a second Release run with the Linux run ID and the digest of the Mac checksums. GitHub rejects altered files and refuses to replace a newer stable release. GitHub assembles all three platforms, verifies the draft, publishes it and pins the packages. Close the issue after verifying the release and pins.

If a Mac upload fails, rerun the same command against the same draft. If publication succeeds but pinning fails, rerun only the failed jobs of the second workflow. Do not start a new release for that version.

If workflow files change on main while a release is pending, GitHub can reject tag creation or a draft update with the default token. Configure `RELEASE_TAG_TOKEN` for this repository with Contents and Workflows write access for that case. Only draft reservation and publication use it. Never change the target commit to work around a permission error.

### Weekly installation check

Operations tests the public installer on both Linux architectures. For the equivalent Mac check, start a clean Apple silicon macOS VM with Nix and a trusted checkout. Run `sh infra/cicd/check-install.sh` inside the guest. The command installs the public stable tools into the guest account, checks that their versions match and exercises a new project. Keep the guest free of release credentials. VM scheduling is tracked in [#1137](https://github.com/neohaskell/NeoHaskell/issues/1137).

### Cache configuration

Before enabling the merge queue, configure the `ci-cache` environment for `gh-readonly-queue/main/*` branches and give it the `CI_CACHE_AUTH_TOKEN` environment secret with write access to the NeoHaskell cache. The queue checks signed substitution before its CI gate passes.

Run `sh infra/cicd/pin-rotate.sh --dry-run VERSION` to preview retention. Review the oldest retained complete stable release and every proposed deletion. Run apply only after the operator approves the plan. A failed release retires no pins.
