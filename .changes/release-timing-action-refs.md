---
group: platform
component: Framework
impact: none
category: Fixed
---

## Summary

The release timing verifier accepts supported refs for the exact Actions it measures and checks matching setup and cleanup refs. Release validation accepts dependency-only updates from major-only Action tags such as `v5` to dotted tags such as `v7.0.1`. These changes update internal release checks only. Framework APIs and published package contents do not change.
