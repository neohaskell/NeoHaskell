---
group: platform
component: CLI
impact: none
category: Fixed
---

## Summary

The neoctl CI test uses the starter toolchain and checks that it reuses the framework libraries compiled earlier in the job. Pull requests still run neoctl tests through the installed CLI.
The change applies only to repository CI.
