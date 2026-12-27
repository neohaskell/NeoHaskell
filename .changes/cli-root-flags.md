---
group: platform
component: Framework
impact: compatible
category: Fixed
---

## Summary

Run your app with `--help` or `-h` to see its name, description, and available
commands, even if you haven't added any commands yet. With a valid version in
`CliTransport`, `--version` prints the app name and version. These flags run
without calling a command handler. You don't need to change your app.
