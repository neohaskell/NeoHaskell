---
group: platform
component: Framework
impact: compatible
category: Fixed
---

## Summary

You can now use `Config.field @(Redacted Text)` with `Config.secret` to load an
unquoted API key from an environment variable. The configuration compiles and
keeps the key hidden when you print it or encode it as JSON.
