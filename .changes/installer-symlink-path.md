---
group: platform
component: CLI
impact: compatible
category: Fixed
---

## Summary

You can install or update NeoHaskell when a shell startup file such as
`~/.zshrc` is a symbolic link. The installer leaves your shell files alone and
verifies both commands in `~/.local/bin`. If your shell finds an older version,
put that directory first on `PATH`. Check `neo --version` and `neoctl --version`
in a new shell.
