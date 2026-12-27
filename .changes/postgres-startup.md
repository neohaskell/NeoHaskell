---
group: platform
component: Framework
impact: compatible
category: Fixed
---

## Summary

If PostgreSQL refuses a connection when your app starts, the error now tells you
how to check the server or start it with Docker Compose. Authentication and
permission errors give separate advice. You don't need to change your app.
