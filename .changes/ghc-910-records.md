---
group: platform
component: Framework
impact: breaking
category: Breaking changes
---

## Summary

The framework supports GHC 9.10.3. If a service registers the same command name twice, the compiler now reports the duplicate. Previously the later registration could hide the earlier one.

## Migration

If the compiler reports `Duplicate record field "AddItem"`, find the service that registers `Service.command @AddItem` twice. Keep one registration. When two different command types use the same name, give each a distinct name and update clients that send the renamed command.

Applications that import low-level functions such as `Record.merge` or `Record.set` directly also need changes. For a service, build the command list with `Service.command`. For an independent record that needs updates or merges, use a record library that provides those operations.

`Directory.copy` now respects the process umask when it creates destination directories. If another account needs to traverse the copied tree, create the destination directories with the required permissions before copying.

### Verify

Run `neo build` and `neo test --ci` in the application. Exercise each affected command through its existing transport and check the resulting event or state.

## Agent prompt

```text
Migrate this application to the framework's unique service command names. Find duplicate Service.command registrations in the same service. Keep one registration for repeated uses of the same type. If different types share a name, identify affected clients before renaming the command. Check direct Record imports for removed large-anon operations. Preserve command behavior and run neo build, neo test --ci, and the affected dispatch scenarios. Report the registrations, client changes, and results.
```
