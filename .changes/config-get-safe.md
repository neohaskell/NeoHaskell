---
group: platform
component: Framework
impact: compatible
category: Added
---

## Summary

Use `Config.getSafe @AppConfig |> Task.asResult` in code that can run before startup. A test without a running application can now check for `Err Config.NotInitialized` without catching a panic. Existing `Config.get` calls need no changes.
