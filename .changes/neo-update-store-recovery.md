---
group: platform
component: CLI
impact: compatible
category: Fixed
---

## Summary

`neo update` reports which store paths it can reuse and fetches missing paths from the release caches. You can authorize repair of mismatched paths in the shared Nix store. Rerunning the update reuses completed repairs and activates the release after verification.
