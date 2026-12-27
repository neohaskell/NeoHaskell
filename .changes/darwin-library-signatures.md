---
group: platform
component: CLI
impact: compatible
category: Fixed
---

## Summary

On Apple silicon, generated projects now sign the Haskell libraries the compiler loads even when the project and starter use different tool versions. This fixes a native release build failure in `neoctl`.
