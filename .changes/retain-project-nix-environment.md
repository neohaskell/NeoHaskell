---
group: platform
component: CLI
impact: compatible
category: Fixed
---

## Summary

`neo build`, `neo run`, and `neo test` keep the project's Nix shell and package plan available after garbage collection. An unchanged project can reuse its dependencies when you return to it.
