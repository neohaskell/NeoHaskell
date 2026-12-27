---
group: platform
component: Framework
impact: compatible
category: Fixed
---

## Summary

When an inbound worker successfully emits a command, it now resets its restart delay to one second. Previously, the worker kept the longer delay from earlier failures. Consecutive failures still double the delay up to 60 seconds. You don't need to change your app.
