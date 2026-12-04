---
group: platform
component: CLI
impact: none
category: Improved
---

## Summary

Native Nix builds of `neo` can reuse compiled Cargo dependencies across updates to CLI source and embedded assets. Each sealed build compiles the current CLI and runs its existing package tests. This changes release build inputs without changing the installed command or its assets.
