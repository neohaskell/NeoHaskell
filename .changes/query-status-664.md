---
group: platform
component: Framework
impact: compatible
category: Fixed
---

## Summary

Query reads that overlap a rebuild now return HTTP 503 with `X-Query-Status: rebuilding` instead of a generic HTTP 500. Retry the read after the rebuild. If the rebuild fails, the header says `failed` and the JSON body gives the reason. No application changes are required.
