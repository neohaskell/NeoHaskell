---
group: platform
component: CLI
impact: none
category: Improved
---

## Summary

Release workers no longer upload a second copy of Nix build outputs through GitHub. They check cache metadata concurrently and keep the same signature and package identity checks. Maintainers can inspect timing evidence for each platform. Installer contents and generated app checks do not change.
