---
group: platform
component: CLI
impact: compatible
category: Fixed
---

## Summary

On Apple silicon, the Nix installer now loads the system character conversion library at launch. You can run `neo-installer --version` without a library validation error. Existing projects need no changes.
