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

[Release](../../.github/workflows/release.yml) checks the exact push to main. It selects one candidate if the push adds or changes a compatible or breaking fragment. The candidate needs a successful main merge group from CI with the same tree and a live verified source archive. A cache recovery, a docs-only push or a push with only internal fragments cannot start a release, even when older product notes remain unreleased.

The version and notes cover all changes since the latest stable tag reachable from the selected commit. A delayed push for A can still ship A after main advances to B. If B already owns the draft or has shipped, A cannot replace it. The release queue holds up to 100 waiting runs. Git ancestry and the reserved draft determine precedence. A duplicate leaves the original run in charge. A failed draft blocks newer candidates until you finish it. For a blocked push that has no reservation, use **Re-run all jobs** after that release to calculate a new version from the same push. The next qualifying push also includes any pending notes.

Both Linux packages must pass before the standard Apple silicon runner starts. PRs and merge groups have no Mac dependency. The handoff summary becomes available as soon as Linux finishes. You can use the fallback while the hosted Mac waits.

Use an Apple silicon Mac with Nix, Python 3, Rustup, Xcode Command Line Tools and authenticated GitHub CLI access. For publication, install the Cachix CLI and supply a cache write token in `CACHIX_AUTH_TOKEN` locally. The GitHub environment secret stays on GitHub. The maintainer needs permission to upload draft assets and dispatch workflows.

The queue records its signed output hashes alongside the verified commit and tree. The release compares them with the derivations after freezing the version and starter files. A Rust dependency output is eligible for reuse when it is already cached. It is a build input, so a miss does not add it to the publication roots. The protected publisher limits new project outputs to 100 MiB of uncompressed NAR data.

### Upgrade from older clients

Clients through 0.20.3 expect framework tags in the starter Cabal project. They also skip releases whose verified queue commit landed unchanged on main. Include the [one-time installer upgrade](../../neo/nix-setup.md#upgrade-an-older-cli) in the announcement for the first release with either change. Existing clients retain their original validation rules. Preserve the exact queue and main commits in the manifest.

The release producer checks the starter source against the frozen inputs. The updater verifies the asset hashes and the locked framework revision and NAR hash. It treats the flake and Cabal source as opaque bytes.

### Rehearse without publishing

1. Apply the `run-full-ci` label to a pull request targeting main. Wait for its CI gate to pass.
2. Push that exact head to a branch under `release-rehearsal/`.
3. Open the Release run for that branch. The hosted Mac checks the three signed reports and assembles the distribution with disposable keys. To repeat the same check locally, run `python3 installer/release/finish_macos.py RUN_ID` with the Release run ID.

### Finish a delayed release

1. Open the fallback issue or the Linux handoff summary. Check the revision and the artifact expiry.
2. On Apple silicon, run `python3 installer/release/finish_macos.py RUN_ID --publish` from a trusted checkout. Use the original Release run ID. The command checks the Linux artifact IDs and digests, builds the frozen revision and stages a checksum-addressed Mac archive. It dispatches the same finalizer as the hosted Mac.
3. Check the finalizer and the pins. Close the fallback issue after publication.

The Mac stores verified files in `~/Library/Caches/NeoHaskell/macos-release/RUN_ID/`. Retry the same command after an interrupted upload. GitHub serializes publication, checks the original three packages and reads back signed cache data. Only the finalizer uploads public assets. A late Mac cannot change them.

After the pin migration, never re-run a workflow revision that creates versioned pins. It can recreate permanent pins even for an already published release. For runs that use the current pin policy, use **Re-run failed jobs** on the original run to retry a failed build or finalizer. A successful handoff freezes the original Linux archives. Never replace them on retry. If the archives expire, stop and review the draft before starting a new candidate. If a pending pin fails, the draft stays private. If promotion fails after publication, the pending pins protect the published release. Retry the finalizer to reconcile only the missing changes. After an interrupted draft upload, the finalizer resumes the first verified Mac archive even if the second Mac produced different bytes.

For an intentional release, dispatch Release on main with the matching verified queue run and select `publish`. Leave `finish_run` and `mac_sha256` empty. This uses all pending product notes. Leave `publish` off to rehearse. The existing `RELEASE_TAG_TOKEN` can authorize draft and tag operations if workflow files have changed since the frozen revision. Never change the target commit to work around a permission error.

### Measure a release

Use `gh run view RUN_ID --json createdAt,updatedAt,jobs` for the overall interval and individual job start and end times. Compare Mac start with the end of **Prepare the Mac command** for the queue wait. Measure both Linux jobs separately and use their overlapping wall-clock interval for elapsed time. The Mac summary reports sampled peak disk use. The rehearsal receipt separates native work and assembly. For local completion, measure from the original run's creation to the finalizer's end in the second run. Keep both run IDs.

Read each platform's `reuse-*.json` for output identities, `builtDerivations`, `substitutedPaths` and signed queue readback. A verified cache readback can transfer the same path again in an isolated store. Count that separately from the native build.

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

### Release pins

Complete the [one-time migration](cachix-pin-migration.md) before the next release. Draft preparation stops if any versioned release pin remains. Ordinary CI and cache recovery never rotate pins.

The serialized finalizer checks 12 signed roots, four per platform. The pair references the CLI, neoctl and toolchain. Pinning each pair protects its closure. The finalizer uses the [Cachix HTTP API](https://app.cachix.org/api/openapi.json) directly, so the runner needs no local copy of the pairs. Each POST sets `keep` to `{"tag":"Revisions","contents":1}`, the API equivalent of [keeping one revision](https://docs.cachix.org/pins#controlling-retention).

| Point in publication | What protects the tools |
| --- | --- |
| Before the draft advances | The finalizer matches the previous published candidate to `neo-x86_64-linux`, `neo-aarch64-linux` and `neo-aarch64-darwin`. It finishes an interrupted promotion before reusing pending names. |
| Before GitHub publishes | Each `neo-pending-<system>` must point to the verified draft pair. A partial write leaves all three stable pins in place. |
| After GitHub publishes | The pending pins cover the complete new release while the stable pins advance. Both sets then point to the same three paths. |

This bounds retention to six fixed names with one revision each. The two sets can protect different paths during a handoff or after a failure. A stalled handoff can keep those paths indefinitely. The finalizer never deletes pins or chooses old versions for cleanup.

A retry skips matching paths. After a timeout, wait for the inventory to reflect the outcome before retrying. The API documents no conditional write to prevent duplication during a delayed readback.

If a replacement draft has the same version, only a conflicting pending revision that predates the verified candidate asset can advance. Missing or ambiguous timestamps stop that replacement. An existing stable path cannot change at the same version.

[Cachix garbage collection](https://docs.cachix.org/garbage-collection) can reclaim unprotected paths in least recently used order under storage pressure. Expiry does not immediately free disk space. Keep enough pinned capacity for both releases during the handoff. Cachix does not document when it credits a displaced revision against the quota. On HTTP 402, stop, inspect the pinned total and both sets of roots, and retry only when capacity permits. Never drop protection for the latest publication to make room.
