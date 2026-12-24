---
group: platform
component: CLI
impact: compatible
category: Fixed
---

## Summary

`neo update` now accepts a verified release when the merge queue tested the exact commit that reached main. If you use Neo 0.20.3 or earlier and an update is missing, rerun the [installer](https://neohaskell.org/install) to get the new updater. Then run `neo --version` to confirm the installed version.
