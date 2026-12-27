---
group: platform
component: CLI
impact: breaking
category: Breaking changes
---

## Summary

Generated apps use the framework's precompiled libraries. Adding a capability to `neo.json` brings its tools into the project shell. For example, `nh-integration-video` includes FFmpeg. Repeated builds reuse the shell and leave unchanged project files in place.

## Migration

If you use NeoHaskell 0.20.3 or earlier, run `curl -fsSL https://neohaskell.org/install | sh` once after this release ships. Older updaters expect Git tags in the starter. Check that `neo --version` and `neoctl --version` match the new release. The upgrade leaves your projects unchanged.

Use Linux on x86-64 or ARM64, or macOS on Apple silicon. The new shell does not support Intel macOS. Existing 0.20.3 projects can continue to build with their original locked Haskell.nix shell and Cabal files. To switch to precompiled packages, set `neo-version` in `neo.json` to a revision with the split packages and `mkNeoProject`, such as `53849361b53bf819ffe910164b311cc7f9fb4989`.

Move package selections from custom `nix/hix.nix` settings into `neo.json`. For example, add `"hackage:extra": "*"` under `dependencies`. The generated flake no longer reads Haskell.nix overrides. Use `neo build` and `neo test` for Git and file dependencies. Direct Nix app targets cannot honor those source choices. Run standalone Cabal commands in `nix develop .#ci` so they can find the registered framework libraries. Use `nix develop .#dev` for editor tools.

### Verify

Run `neo build` twice, then `neo test`. Check that the second build reports the app is up to date.

## Agent prompt

```text
Check the target platform and the framework revision in neo.json. If the project predates the split framework packages, use revision 53849361b53bf819ffe910164b311cc7f9fb4989 or a compatible later release. Preserve custom dependencies and version constraints when moving them from nix/hix.nix to neo.json. Report any custom settings that have no equivalent. Run neo generate, neo build twice, and neo test. Report the changed files, test results, and any framework units that Cabal compiled.
```
