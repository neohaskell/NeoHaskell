# Check the NeoHaskell dialect

Run `nix develop --command sh infra/cicd/lint-dialect.sh` from the repository root. Read the [dialect configuration](../../../../.hlint.yaml) before changing an ownership restriction. Review any changes to strictness or language extensions with the [language extensions skill](../../neohaskell-language-extensions/SKILL.md).

HLint checks syntax. Preserve runtime tests for lazy patterns, exception boundaries and concurrency behavior.
