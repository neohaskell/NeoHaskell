---
name: neohaskell-test
description: Write specs with the NeoHaskell test DSL and run doctests, Cabal tests and the Hurl testbed.
---

# NeoHaskell test runs

Run the repository commands through the [pinned Nix shell](../nix-haskell-tools/SKILL.md). The [CI workflow](../../../.github/workflows/ci.yml) owns the exact doctest package database and flags.

- Run all declared Cabal test suites with `nix develop .#ci --command cabal test all --test-show-details=direct`.
- Run the PostgreSQL and Hurl testbed with `nix develop .#ci --command bash testbed/scripts/run-tests.sh`.
- For a focused Hspec selection, run the [TDD runner](../tdd/SKILL.md) with `nix develop --command .agents/skills/tdd/scripts/test-match <pattern> [suite]`.

## Writing package tests

Keep all package test sources under the owning package's `test/` directory.
Never create a sibling test directory. Prefer the existing test suite or
test package. When a spec needs a production module, import it from the owning
library. Expose the module from that library under its normal name if needed.

Use unqualified `import Test` from `nh-contracts-test-kit` in every new spec.
Write `spec :: Spec Unit` with `describe` and `it`. Pass the expected value first
to `shouldBe`, as in `actual |> shouldBe expected`.
Do not import `Test.Hspec` directly or qualify the test DSL. Use the fixture
hooks from `Test` for supported types and manage other fixtures in `Task`.

## Configuring the Hspec runner

Configure discovery through a one-line `Main.hs` containing
`{-# OPTIONS_GHC -F -pgmF hspec-discover #-}`. Put examples in `*Spec.hs`
modules exporting `spec` and list them in the suite's Cabal `other-modules`.
Keep `hspec-discover` in Nix `testToolDepends`. The pinned shell supplies the
executable for offline Cabal runs.

Compose shared conformance specs from a discovered module when they live
outside the discovery directory.
Keep an explicit launcher only if the executable must handle a separate
protocol before Hspec reads its arguments. Document that reason in `Main.hs`
and keep the examples in a separate spec. Pass the real executable path to
specs that re-run the suite as a subprocess.

Run the suite and check its example names and counts against the previous run.
Verify a focused match and confirm an unmatched selection fails with
`--fail-on=empty`. Keep setup and teardown checks for external resources.

## Prepare PostgreSQL for service suites

Use an owned disposable PostgreSQL instance at `localhost:5432` for the full
suite and full guide evidence runs. Create the `neohaskell` database and a
`neohaskell` role with password `neohaskell` and permission to create databases
when you provision that instance. Other service specs use that database directly.
`FILE_UPLOAD_TEST_DB` isolates only the file-state fixture.

Before each run, create a separate disposable file-state database and export its
name for the whole command. The fixture resets its tables and rejects an unset
name or `neohaskell`. Run from the repository root in the same shell:

```sh
unset PGOPTIONS
export FILE_UPLOAD_TEST_DB="nh_file_upload_$(python3 -c 'import uuid; print(uuid.uuid4().hex[:12])')"
PGPASSWORD=neohaskell nix develop --command createdb -h localhost -p 5432 -U neohaskell "$FILE_UPLOAD_TEST_DB"
nix develop --command cabal test all --test-show-details=direct
```

Keep `PGOPTIONS` unset throughout the run. A global fixture schema override can
break the fresh databases that the testbed creates. For full guide evidence,
keep `FILE_UPLOAD_TEST_DB` exported and run the consumer skill's
`agent-docs-check --verify-evidence` command after this database setup.

For only the focused file-state fixture, a dedicated disposable database on an
existing server is sufficient. Use the same creation command and connection
settings above. Run the focused command in the
[testbed instructions](../../../testbed/README.md#generate-and-download-an-owned-pdf).

These commands exercise the local development build. Use optimized-build, generated-consumer, cross-platform, or CI checks when those contracts matter. Report any missing database or testbed run as incomplete coverage.

Framework export, TH marker and generated-API changes also require
[NeoHaskell consumer verification](../neohaskell-consumer-verification/SKILL.md).
Review its starter and testbed migration requirements and run the generated-project
contract alongside the affected testbed checks. A passing framework suite does
not replace those consumer checks.

For workflow path selection, see [CI verification](references/ci-verification.md).
