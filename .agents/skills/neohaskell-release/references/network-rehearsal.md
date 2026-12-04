# Protected-main network rehearsal

## Before dispatch

Dispatch `release-rehearsal.yml` on protected `main` in `neohaskell/NeoHaskell`. It takes no inputs and uses the event commit for both tooling and source. The workflow uses the repository's existing Cachix credential and writes one-day pins under its reserved `ci-rehearsal-neohaskell-<run>-<attempt>-<system>` names. Its artifacts use a separate namespace and layout from the production candidate.

Cachix automatically collects eligible paths when the account reaches its storage limit. Release pins protect published installers. The rehearsal limits the uncompressed closure to 12 GiB on each Linux runner and 16 GiB on Apple Silicon. [Cachix garbage collection](https://docs.cachix.org/garbage-collection).

The workflow checks Cachix CLI support for bounded pushes and finite pins. After publishing signed packages, it reads back each pin's root, one-day retention, and initial revision. A failed run can leave uploaded paths or a finite pin. Expiry makes unprotected paths eligible for Cachix collection. Rerun **all jobs** to get a new attempt namespace.

## Read the run

Use GitHub's timestamps and job logs for the exact run attempt.

```sh
repo=neohaskell/NeoHaskell
gh api "repos/$repo/actions/runs/$RUN_ID/attempts/$RUN_ATTEMPT" \
  --jq '{head_sha, created_at, run_started_at, updated_at, conclusion}'
gh api --paginate "repos/$repo/actions/runs/$RUN_ID/attempts/$RUN_ATTEMPT/jobs?per_page=100" \
  --jq '.jobs[] | {id, name, created_at, started_at, completed_at, conclusion, steps}'
gh run view --repo "$repo" "$RUN_ID" --attempt "$RUN_ATTEMPT" --log
```

1. Check the SHA and confirm that the seed, all three platform jobs, and all four named archive downloads succeeded. The download action fails on a missing archive or digest mismatch.
2. Use job start and finish times to count setup, checks, artifact upload, and post-job cleanup. Follow the dependency path through the seed, platform jobs, and transfer. Include the gaps while downstream jobs waited. Use the run creation time for the initial wait on the first attempt.
3. Identify which required Rust, Nix, or Cabal outputs were available before the measured change. For outputs produced for that change, record the producer runs, their queue and execution times, and how the rehearsal consumed them. Count overlapping jobs only once on the critical path. Leave the 600-second end-to-end target unverified if you cannot establish when required inputs became available.
4. Use the Rust cache action, Nix, Cachix, and Cabal logs to distinguish restores, substitutions, compilation, and uploads. The rehearsal Rust action uses the stable `ci-rehearsal-neohaskell-rust-v1` prefix. Label the timing with the tested SHA, attempt, and observed cache state. Production planning, candidate assembly, publication, and reconciliation require production evidence.

[GitHub job timestamps](https://docs.github.com/en/rest/actions/workflow-jobs#list-jobs-for-a-workflow-run-attempt). [GitHub CLI log options](https://cli.github.com/manual/gh_run_view).
