---
group: platform
component: CLI
impact: compatible
category: Fixed
---

## Summary

New projects on Linux and Apple silicon reuse the pinned framework compiler and libraries during `neo build`, `neo test` and `neo run`. The starter and neoctl can build with an empty Cabal cache.
