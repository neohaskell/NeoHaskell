# Protected-main network rehearsal

## Before dispatch

Only dispatch `release-rehearsal.yml` on protected `main` in `neohaskell/NeoHaskell`. Verify the exact main commit and obtain approval for the cache write. The workflow takes no inputs and cannot promote a release. It uses the event commit for the workflow, tooling, and source.

Confirm the owner has reserved `ci-rehearsal-neohaskell-<run>-<attempt>-<system>` for this workflow. The Cachix token is cache-wide. The namespace and absence checks do not prevent another holder of the token from writing the same pin. Do not dispatch without exclusive use of the namespace.

Confirm available cache headroom for up to 40 GiB of logical NAR bytes for one non-overlapping run. This conservative upper bound adds the 12 GiB cap for each Linux platform and the 16 GiB cap for Apple Silicon macOS. Allow extra headroom for overlapping unexpired runs. The caps describe logical closure sizes. Check account quota and compressed transfer sizes separately.

Confirm the runner Cachix version supports `pin --keep-days` and the public cache exposes the pin list. Rehearsal checks the actual CLI flags before writing, then checks the root, one-day retention, and initial revision through the anonymous Cachix readback. A failed run can leave uploaded paths or a finite pin. Expiry makes unprotected cache paths eligible for collection. It does not delete them immediately. Rerun **all jobs** to get a new attempt namespace, including a new seed. Do not reuse a prior attempt's seed or pin.

## Check the timing record

From a checkout of the measured commit, run:

```sh
.agents/skills/neohaskell-release/scripts/release-timing --rehearsal \
	--run-id "$RUN_ID" --run-attempt "$RUN_ATTEMPT" \
	--workflow-revision "$REVIEWED_SHA" --evidence "$NEW_EVIDENCE_DIR"
```

The verifier checks the hosted job records, exact archive digests, and downloaded payload identities. It sums seed, platform, and hosted transfer execution for each platform, including the offline release-engine self-tests, job setup, and cleanup. It reports elapsed path time and queue separately. A sample over 600 seconds or missing required work fails. An offline fixture cannot establish hosted timing.

The Rust action uses the stable `ci-rehearsal-neohaskell-rust-v1` Actions cache prefix. A miss or fallback restore must include post-job cleanup and a complete upload in the timing record. An exact restore can use the action's up-to-date path. These states describe the Rust cache only. Use the build, Nix, and Cachix evidence to classify the full run.

Rehearsal times the checks that ran at the reviewed source commit. Production still has its own planning, provenance verification, candidate assembly, publication, and reconciliation. Use production evidence to time those operations or to certify an immutable release attempt.

The report distinguishes a deduplicated push from a push with observed logical NAR bytes. It does not infer changed-input performance from an upload. Compare the exact revisions, input changes, build logs, and upload observations before labeling changed-input or warm samples. Do not apply a sample to a different historical release attempt.

The Linux x86-64 bundle contains build and test Cabal plans and registration identities for the installed package and standalone consumer. Compare the effective Cabal store, compiler, unit registrations, and plan inputs before claiming reuse across their HTTPS and local Git source origins.
