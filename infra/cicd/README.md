# Build and release NeoHaskell

Pull requests run the checks selected in [CI](../../.github/workflows/ci.yml). The merge queue verifies the combined tree before it reaches main. The release workflow checks that tree identity before using its build inputs. [Operations](../../.github/workflows/ops.yml) deploys website changes and tests the current checkout’s bootstrap and CLI pair weekly.

| Task | Command from the repository root |
| --- | --- |
| Check release fragments against the base | `sh infra/cicd/release-notes.sh check origin/main` |
| Preview the next version and notes | `sh infra/cicd/release-notes.sh render` |
| Check the dialect | `nix develop --command sh infra/cicd/lint-dialect.sh` |
| Test a packaged CLI against this revision | `sh infra/cicd/smoke-consumer.sh /absolute/path/to/neo "$PWD" "$(git rev-parse HEAD)"` |
| Run helper regression fixtures | `sh infra/cicd/tests.sh` |

## Workflow checks

Every PR and merge group runs workflow lint and the framework selection tests. Edits confined to `ci.yml` or `.github/ci-paths.yml` skip component builds. A same-repository PR with the `run-full-ci` label can rehearse those builds. A change to `release.yml` also selects the CLI package in the queue because its tests use the release workflow as a fixture.

## Dependabot and the merge queue

Maintainers must queue updates while [GitHub excludes the built-in token from merge queues](https://docs.github.com/en/code-security/tutorials/secure-your-dependencies/automate-dependabot-with-actions#enabling-automerge-on-a-pull-request). This temporarily suspends the patch and minor automation in [ADR-0074](../../docs/decisions/0074-dependabot-auto-merge.md). Major updates still require manual review and carry the `dependency-major` label.

1. Review the current diff and head commit. A successful triage check only classifies the update.
2. After approval and a green PR gate, add the reviewed head to the queue from the PR.
3. Check that [CI](https://github.com/neohaskell/NeoHaskell/actions/workflows/ci.yml?query=event%3Amerge_group) starts on the queue commit. If no run appears, check the queue entry and its actor before retrying. The PR gate cannot replace the queue gate.

## Framework test selection

An ordinary PR builds the framework packages and runs the named checks whose Nix derivations changed between the base and head. The comparison includes transitive inputs, such as a package used only by a conformance suite. Git's tracked Cabal manifests identify package directories before Nix runs. Markdown-only changes skip the framework job.

Run the scope check against the base commit and your committed changes.

```sh
python3 -B infra/cicd/test_affected_suites.py
python3 -B infra/cicd/affected_suites.py origin/main --scope-only
```

For `affected`, run `python3 -B infra/cicd/affected_suites.py origin/main --output /dev/stdout` to build the affected derivations. The workflow runs the core suites that need PostgreSQL or DNS when their test binaries change. Package manifest changes, standalone fixtures, shared inputs, and unreliable derivation comparisons trigger the full framework gate. The merge queue and `run-full-ci` run the full gate whenever the framework is selected.

Run the flake checks with `nix flake check --no-allow-import-from-derivation`. The CI workflow also runs the compiler fixtures, doctests, and PostgreSQL testbed from Nix-built packages. The generated consumer has its own gate.

## Packaged application tools

Applications returned by `mkNeoProject.package` get their declared runtime tools on a
private `PATH`. For example, an app that depends on `nh-integration-video` through
another library can extract audio without a system FFmpeg installation. With no
runtime tools, the package is the original derivation. The workspace shell also
provides tools for the capabilities it selects.

In a generated project, `neo run` uses the CI shell. Both the CI and development
shells include runtime tools for the capabilities selected in `neo.json`.
To check a fresh starter's editor environment with its original lock, run
`nix develop --command haskell-language-server-wrapper src/App.hs` in the project.
Check that one file worked and none failed.

Run `nix build --impure --no-link --print-out-paths --file nix/tests/video-runtime/default.nix`
to extract audio with an empty ambient `PATH` and check that the packaged `neoctl`
closure excludes FFmpeg.

## Recover missing Linux package outputs

Use [Recover package cache](../../.github/workflows/cache-recovery.yml) when missing package outputs exceed the normal 100 MiB CI budget. Recovery has a fixed limit of 140 MiB (146,800,640 uncompressed NAR bytes). It cannot publish a release or change pins.

1. Run `gh workflow run cache-recovery.yml --ref main -f mode=plan`. This builds or substitutes the current Linux CLI and runs the same package checks as CI. It has no cache write secret and exports no store paths.
2. Review the commit, missing paths and sizes in the run summary. The budget counts every individual 404. The batch API can omit those paths. Cachix may skip them during upload. A 404 alone does not establish a cause.
3. Before publication, obtain approval for the run and for the exact `main` branch in the `ci-cache` environment. Keep the queue rule. Review all jobs that can use this environment before granting branch access. A queue-only environment blocks manual publication.
4. Run `gh workflow run cache-recovery.yml --ref main -f mode=publish`. The workflow tests the current tip again. It accepts no prior run or caller-supplied paths. Both staging and import enforce the cap on the measured misses. A changed tip at the final check stops the upload.
5. Require a successful signed readback and the `signed-outputs` artifact. The publisher restores the package outputs into an empty store with builds off. A failed readback can follow a partial upload. Inspect the missing paths and run a new plan before any retry.

The budget measures uncompressed data. The publisher reports compressed payload sizes and runner network traffic separately. The latter includes other traffic. Repeated builds of the same derivation can differ in bytes. Readback checks the hashes, sizes and references of this run. A plan estimates a later run and never authorizes reuse of its outputs.

## Release verification

GitHub builds Linux x86 and ARM packages. The workflow ends when both packages and the frozen release inputs are available. No GitHub job waits for a Mac.

Use an Apple silicon Mac with Nix, Python 3, Rustup, Xcode Command Line Tools and authenticated GitHub CLI access. For publication, install the Cachix CLI and supply a cache write token in `CACHIX_AUTH_TOKEN` locally. The GitHub environment secret stays on GitHub. The maintainer needs permission to upload draft assets and dispatch workflows.

The queue records its signed output hashes alongside the verified commit and tree. The release compares them with the derivations after freezing the version and starter files. A Rust dependency output is eligible for reuse when it is already cached. It is a build input, so a miss does not add it to the publication roots. The protected publisher limits new project outputs to 100 MiB of uncompressed NAR data.

### Upgrade from older clients

Clients through 0.20.3 expect framework tags in the starter Cabal project. They also skip releases whose verified queue commit landed unchanged on main. Include the [one-time installer upgrade](../../neo/nix-setup.md#upgrade-an-older-cli) in the announcement for the first release with either change. Existing clients retain their original validation rules. Preserve the exact queue and main commits in the manifest.

The release producer checks the starter source against the frozen inputs. The updater verifies the asset hashes and the locked framework revision and NAR hash. It treats the flake and Cabal source as opaque bytes.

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

### Test the current candidate

Build and exercise only the revision under test. Never fetch, reinstall or run an earlier release for verification. Keep previous measurements as evidence. Historical public cache availability is outside the gate.

Operations runs these checks weekly on both Linux architectures. Run the same commands from a trusted checkout on Apple silicon.

```sh
python3 neo/lifecycle/scripts/test_bootstraps.py
sh infra/cicd/check-install.sh
```

The bootstrap tests exercise download and checksum failures using local inputs. The installation check builds the checkout’s `neo-pair`, installs it in a temporary Nix profile, verifies both command paths and versions, checks invalid update and rollback invocations, and exercises a new app with its generated lock and no source override. The profile is separate from your managed installation.

### Test managed installation and recovery

Build the current lifecycle test executable with `nix develop .#neo --command cargo test --manifest-path neo/Cargo.toml --locked -p neo-lifecycle --lib --no-run`. Use the executable path printed by Cargo.

Run the following command as root only inside a disposable Linux Docker container with external networking disabled (`--network none`), its own Nix store, a non-root `jess` account, sudo, Python 3.11 or newer, Git and OpenSSL. The test starts a Nix daemon and configures the container's Nix and sudo policy.

```sh
python3 neo/lifecycle/tests/test_managed_update_recovery.py --test-binary CURRENT_EXECUTABLE
```

The current lifecycle test binary parses the installer arguments and exercises signed install, interrupted repair, retry, update, rollback and bootstrap selection. The disposable store uses small fixture executables so the test can damage and repair their files safely. Both candidate identities come from the same source snapshot. A version overlay distinguishes them. The fixture serves local release metadata and signed Nix archives.

### Cache configuration

Before enabling the merge queue, configure the `ci-cache` environment for `gh-readonly-queue/main/*` branches and give it the `CI_CACHE_AUTH_TOKEN` environment secret with write access to the NeoHaskell cache. The queue checks signed substitution before its CI gate passes.

Run `sh infra/cicd/pin-rotate.sh --dry-run VERSION` to preview retention. Review the oldest retained complete stable release and every proposed deletion. Run apply only after the operator approves the plan. A failed release retires no pins.
