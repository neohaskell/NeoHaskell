---
group: platform
component: CLI
impact: none
category: Improved
---

## Summary

Release CI uses the same project name for both generated app checks so Cabal can select matching dependency versions. The checks still generate separate projects with the packaged and standalone CLI binaries. This change only affects projects created by release CI.
