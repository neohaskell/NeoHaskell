---
group: platform
component: CLI
impact: none
category: Improved
---

## Summary

Native release builds can reuse Haskell outputs when only unrelated files in the framework checkout change. Generated apps still resolve packages from their full pinned framework checkout.
