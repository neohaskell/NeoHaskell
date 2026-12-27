# Migrate the 0.21.0 Cachix pins once

Keep 0.21.0 available while moving its three tool pairs to stable names. This plan covers only the [reviewed inventory](cachix-pin-migration.json) in the `neohaskell` cache. The planner has no write mode. A separate approval must identify the exact names and revisions to retire. Merging this change does not perform the migration.

## Preview the next step

Save a fresh public inventory in a new directory. Repeat this preview before each authorized change and after each response, including timeouts. Keep each snapshot and the corresponding account-wide pinned byte count.

```sh
snapshot=$(mktemp -d)
curl -qfsS --max-time 30 https://app.cachix.org/api/v1/cache/neohaskell/pin -o "$snapshot/pins.json" &&
  python3 -B infra/cicd/plan_cachix_pin_migration.py "$snapshot/pins.json" > "$snapshot/plan.json" &&
  jq '.phase, (.older_pins | length), (.protect_current_pins | length)' "$snapshot/plan.json"
```

The initial result is `retire-older`, 31 and 3. Treat missing names as completed operations only if the previous snapshot and change log explain them. Stop on any drift. The reported starting usage was about 4.99 of 5 GiB pinned. The listing cannot establish the current total or how many bytes each removal frees. Closures overlap.

## Review and execute under separate authorization

The [public API](https://app.cachix.org/api/openapi.json) exposes only the last revision. Three names have two revisions. The original jobs below pushed and read back the same pair paths shown in the inventory. Each job entered its next step within one second of the pin's creation time. The [publisher at the time](https://github.com/neohaskell/NeoHaskell/blob/ab9c0e31d655dbf0b3ee85909b4216f1ffb8d4ab/.agents/skills/neohaskell-release/scripts/releases/installer_platform.py#L204-L213) pinned that exact pair after readback. These records support the inferred paths below. The public listing cannot confirm revision 1 independently.

| Name | Creation time in UTC | Likely revision 1 path from the job |
| --- | --- | --- |
| [neo-0.20.0-x86_64-linux](https://github.com/neohaskell/NeoHaskell/actions/runs/46902843949/job/143562187318) | 2026-12-02 15:29:22 | `/nix/store/1gznwmwizl3qhwyjbbwb8dp31gvjnciq-neo-pair-0.20.0` |
| [neo-0.20.0-aarch64-linux](https://github.com/neohaskell/NeoHaskell/actions/runs/46902843949/job/143562187398) | 2026-12-02 16:11:01 | `/nix/store/sb12m1almpzflbsx4x8mmkxwaj96mm52-neo-pair-0.20.0` |
| [neo-0.20.1-aarch64-linux](https://github.com/neohaskell/NeoHaskell/actions/runs/47100676966/job/144236544707) | 2026-12-03 12:30:59 | `/nix/store/17gkmlbra67z095m08440j25fxzk57n5-neo-pair-0.20.1` |

Drain pre-migration release runs before cutover. Do not retry those workflow revisions afterwards. A retry can recreate permanent versioned pins.

1. Reserve a window with no concurrent publisher or pin writer. Confirm the latest GitHub release is still `neo-v0.21.0`. Verify its frozen metadata, three pair paths and 12 signed roots as described below. Save the original records and revision histories. Check both revisions of the three names above. Deleting a name removes protection for its entire history. Stop if the earlier paths or scope cannot be confirmed.
2. In `retire-older`, retire only the approved records in `older_pins`, one at a time in plan order. Check that the exact record still matches before removing its name. Leave all three `protect_current_pins` intact. Record the pinned total after each change. Expect three legacy names to remain. Do not clear the cache or run garbage collection.
3. In `create-stable`, confirm there is sufficient measured headroom for the next pair. Stop if the available capacity cannot be established. Submit each exact `missing_stable_pins` object once to `POST /api/v1/cache/neohaskell/pin`. Require HTTP 200 and a matching readback before continuing. These names reuse the 0.21.0 paths. Do not assume immediate quota credit or zero incremental cost. On 402 or any unexpected response, stop with the legacy pins intact and recheck usage. Never retry a successful POST.
4. In `verify-signed-roots`, require six names. Match all three stable paths to the current release again. Require revision 1, `Revisions` set to 1, and `orphaned: false`. Repeat the signed check. Only then retire the separately approved current legacy names one by one. On resumption expect three stable names plus the remaining current legacy names. Require the same checks before continuing.
5. In `target-inventory`, record the final pinned bytes and three stable names. Repeat the signed check before allowing another publication. The next protected finalizer creates the [three pending pins](README.md#release-pins). No migration command runs per release.

## Verify the published roots

Run these read-only checks during the authorized migration from the trusted finalizer checkout. Use Bash with GitHub CLI access, jq, Nix and OpenSSL 3. Check both remote tags against the frozen commit. The source directory supplies only the frozen cache configuration. The commands download the published distribution for verification without installing or running it.

```bash
set -euo pipefail
repo=neohaskell/NeoHaskell
revision=b80cde82835ab6279538e5c9688fa7371b4439aa
for tag in neo-v0.21.0 v0.21.0; do
  test "$(git ls-remote "https://github.com/$repo.git" "refs/tags/$tag" | cut -f1)" = "$revision"
done
check=$(mktemp -d)
state="$check/state.json"
distribution="$check/assets"
source="$check/source"
mkdir "$source"
git show "$revision:flake.nix" > "$source/flake.nix"
openssl=$(command -v openssl)
gh api "repos/$repo/releases/latest" | jq -e --arg sha "$revision" '
  select(.id == 498872117 and .tag_name == "neo-v0.21.0" and .target_commitish == $sha
    and .draft == false and .prerelease == false
    and any(.assets[]; .name == "candidate.json" and .state == "uploaded"
      and .digest == "sha256:c38b7d377628ed842b1784f31240d04d0c495c17c59ef869294f7fa0c112b2a7"))
  | {release: .id, tag: .tag_name, version: "0.21.0", revision: $sha}' > "$state"
python3 -B installer/release/finalize.py readback "$state" "$distribution" &&
  python3 -B installer/release/finalize.py verify-signed-roots "$distribution" "$source" "$openssl" &&
  jq -r '.packages | to_entries[] | [.key, .value.pair.store_path] | @tsv' "$distribution/candidate.json"
```

Require all checks to succeed. Match every printed pair to its platform in `current` and each new stable record. The inventory planner cannot verify signatures. Stop if the frozen state, release assets or signed metadata are unavailable.

## Recover from interruption

Keep every verified copy of the current pairs pinned. Resume from a fresh preview and the change log. Before the last three retirements, the original 0.21.0 pins remain the fallback. Afterwards, retain the stable pins even if the workflow rolls back. To restore a legacy name, obtain separate approval and re-pin the saved exact paths with their original policy in revision order only if still available and within quota. Verify the resulting paths and signatures again. Revision IDs and timestamps can change, so stop and review the new inventory. Once Cachix collects an unprotected path, the inventory alone cannot restore its contents.
