# Release timing evidence

Run this command from the repository root after a production release build. Use the full workflow revision and the frozen release preparation revision. They can differ on a retry. The command uses `gh` to read Actions metadata, logs, and artifact archives. It does not start a workflow or publish anything.

```sh
.agents/skills/neohaskell-release/scripts/release-timing \
  --run-id <actions-run-id> --run-attempt <actions-run-attempt> \
  --workflow-revision <workflow-commit> --source-revision <release-preparation-commit> \
  --release-attempt <release-plan-id> --evidence .agents-state/release-timing/<sample>
```

Use a new evidence directory for each capture. Add `--offline` to rerun the check against archived evidence. Keep the archives and logs together. An offline check verifies their consistency, not their origin.

A passing sample has every required hosted platform job and its exact seed and output archives in one Actions attempt. The 600-second limit uses each platform's full job interval, including setup, transfer, and post-job cleanup. The JSON report lists preparation and seed time, the time from preparation start to each platform's finish, and job queue time separately. Release promotion is outside the platform limit.

The report counts cache activity visible in the logs. These counts do not establish cache compatibility, invalidation, or a cold or warm cache condition. Retain independent evidence for those conditions before comparing samples. A passing sample does not prove a speedup or establish that a cold build meets the same limit. The checker does not promote archives or replace the production artifact and signature checks.

## Check metadata without publishing

Run `python3 .agents/skills/neohaskell-release/tests/test_release_nix_metadata.py` with Nix and OpenSSL on `PATH`. The test uses a loopback server and a signed disposable file cache. To exercise the Nix client installed on the Apple Silicon release runner, dispatch `test-macos.yml` with `check=release-metadata` on the reviewed branch. This check does not build or upload release assets.

The existing `toolchain` choice still exercises the complete Nix toolchain closure. It verifies signed metadata in a disposable cache before acquisition into an empty store. It then checks retention and offline use after garbage collection. Its time does not represent a production Cachix push, pin, or complete release job.
