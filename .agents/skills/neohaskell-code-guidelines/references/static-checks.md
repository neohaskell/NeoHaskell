# Check the NeoHaskell dialect

Run `nix develop --command sh infra/cicd/lint-dialect.sh` from the repository root. Read the [dialect configuration](../../../../.hlint.yaml) before changing an ownership restriction. Review any changes to strictness or language extensions with the [language extensions skill](../../neohaskell-language-extensions/SKILL.md).

HLint emits syntax findings using the applicable Cabal language settings. The [source policy](../../../../.hlint/source_rules.py) checks imports before reporting Boolean cases and redundant `fmt` conversions. It rejects direct `LinkedList Char` inputs in top-level function signatures, including callback inputs. Local HLint suppressions still apply to ordinary style findings. Ownership restrictions and findings confirmed by the source policy remain mandatory.

The signature check recognizes direct imports, aliases and named Core reexports. Result types, container-wrapped inputs and the two owning conversions in `Text` and `Path` are allowed. The policy does not infer types or expand type synonyms. Preserve runtime tests for lazy patterns, exception boundaries and concurrency behavior.

The [language profile resolver](../../../../.hlint/cabal_extensions.py) uses Cabal component source directories, common stanzas, and compiler flags. Source `Strict` and `NoStrict` pragmas take effect in source order. The gate preserves original filenames and line numbers. It stops with a setup error for ambiguous or unmapped sources, unsupported Cabal conditionals, source `OPTIONS_GHC` language flags, or source `LINE` directives.

Run `nix develop --command python3 .hlint/tests.py -v` to exercise accepted and rejected source fixtures through the gate.

The [CI workflow](../../../../.github/workflows/ci.yml) also rejects literal agent workspace paths in tracked application and test source across the repository's supported source extensions.
