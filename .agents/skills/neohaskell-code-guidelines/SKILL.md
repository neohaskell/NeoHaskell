---
name: neohaskell-code-guidelines
description: NeoHaskell package layout and code style for writing and reviewing .hs code in this repository.
---

| Use | Never |
|---|---|
| `x \|> foo \|> bar` | `bar $ foo x`, `$` |
| `do let y = expr` | `let..in`, `where` |
| `case x of` | patterns in function head |
| `\modifier -> case modifier of …` | `\case`, `\cases` or a `LambdaCase` pragma |
| `if cond then a else b` | `case cond of True -> …` |
| Named helpers with one abstraction level; orchestration reads top-to-bottom | nested control-flow pyramids, orchestration mixed with branch mechanics |
| Comments that explain constraints or intent | comments narrating what code does; extract a named function instead |
| Early-exit sentinel guards in `Task` validation | nested if/case pyramids |
| `[fmt\|Hello #{name}!\|]` | `<>` / `++` for strings |
| `Result err val`; convert foreign `Either` with `Result.fromEither`, then match `Ok`/`Err` | matching foreign `Left`/`Right` outside the Result conversion owner |
| `Task err val` | `IO` |
| `Task.yield v` | `pure`, `return` |
| `forall element result.` | single-letter type params |
| `import Foo (Foo); import Foo qualified` | unqualified imports except `import Test` in specs |
| nhcore Core modules (`Text`, `Array`, `Char`, `File`, `Path`…) | raw `Data.*` / `System.*` / `Ghc*` imports |

Name each lambda argument before matching it, even when the language edition
enables `LambdaCase`. Preserve the arity, pattern order and evaluation of the
original expression when converting existing code. Keep the project's language
edition and the consumer's other extensions intact.

For every new Haskell module, follow [module documentation](../neohaskell-module-docs/SKILL.md). Before changing source pragmas or Cabal extension settings, follow [language extensions](../neohaskell-language-extensions/SKILL.md).

## Package layout

Keep production Haskell library modules under the owning package's `src/`
directory. Do not add a source root or compile a module in both library and
test components to keep it private. Follow the
[package test conventions](../neohaskell-test/SKILL.md#writing-package-tests).

## Readable service code

Read [Name for the reader](../principle-name-for-the-reader/SKILL.md) before choosing module, type, or operation names. For service orchestration, exception boundaries, outcome types, serialization, or test resources, read [service design](../neohaskell-best-practices/references/readable-services.md).

Run `nix develop --command sh infra/cicd/lint-dialect.sh` as described in the [static checks](references/static-checks.md) after changing Haskell or tracked application and test code. These checks own the executable subset of the rules. Review the remaining design decisions against their owning skills.

## Application examples

Write generated starters, testbed modules, documentation examples and fixtures
that represent user applications in NeoHaskell's application dialect. Use the
framework markers for the instances they generate. Use `newtype` when it models
the domain. Never use explicit `stock` or `via` deriving strategies in these
application examples.

Keep each deriving clause only for a concrete framework constraint or an
operation the example actually performs. Remove unused `Eq`, `Ord` and `Show`
instances. GHC supplies `Typeable` automatically, so omit explicit `Typeable`
deriving. Keep `Generic` and serialization instances when an actual codec needs
them and a framework marker does not supply them. Apply
[Minimize Reader Load](../principle-minimize-reader-load/SKILL.md) to declarations,
imports and annotations as well as control flow.

Framework implementation and compiler fixtures that test GHC integration can
use the GHC machinery their internal contracts require. Keep that machinery
inside the owning framework boundary.
