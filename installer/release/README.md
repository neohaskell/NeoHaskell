# Verify a release handoff on Apple silicon

The hosted Mac runs this check after Linux completes. To repeat it locally, follow the [read-only rehearsal steps](../../infra/cicd/README.md#rehearse-without-publishing) for the open PR. Use a trusted checkout of the same revision. Keep the rehearsal branch available while the Mac fetches the frozen commit.

```sh
python3 installer/release/finish_macos.py RUN_ID
```

Use the Release run ID. The command checks each archive against the digest GitHub recorded for that run. It pins the artifact IDs and digests for retries. A replacement archive requires a new run. The Mac uses the frozen revision even if main has advanced.

Each host copies its actual tool pair into a temporary file cache. A disposable key signs the closure. The host checks the signatures and restores the pair with builders disabled. Allow disk space for the compressed cache and one uncompressed copy of the closure.

The Mac checks the three signed reports and assembles the distribution in a temporary directory. The report keys prove signature consistency. GitHub authenticates the Linux archives, and the hosted runner or local maintainer controls the Mac files. The rehearsal cache identity fails production validation. The rehearsal cannot confirm availability in Cachix or publish a release.

Read `~/Library/Caches/NeoHaskell/macos-release/RUN_ID/rehearsal.json` for the frozen inputs, target and asset checksums, and elapsed milliseconds. The first interval includes queue time through completion of the handoff job. The wait ends at command invocation. Mac time includes downloads, checkout, build and verification. Assembly includes signature checks and bundle verification. Repeating the command checks the original Linux downloads and reuses the verified Mac files.
