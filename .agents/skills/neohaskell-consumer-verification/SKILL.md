---
name: neohaskell-consumer-verification
description: Verify generated projects, starter and testbed freshness, source-owned agent guidance, or the embedded IDE bundle. Use when framework exports, Template Haskell markers, generated APIs, starter dependencies, CLI generation, guidance accuracy or IDE sources change.
---

# NeoHaskell consumer verification

Use this skill when a change can affect a project created by `neo new`, the
embedded starter, the generated build and runtime path, or the bundled IDE
frontend. The full contract tests a consumer-visible result. A script
self-test checks only its orchestration or comparison logic.

## Framework changes include their consumers

Every developed public NeoHaskell feature needs a working example in the
repository testbed. Exercise the public API in testbed application code, assert
its observable behavior with a maintained automated testbed scenario, and give
concrete commands to run the example and its test in testbed documentation.
Add or update these in the feature PR. Unit tests, compiler fixtures,
generated-project checks, and
documentation snippets are useful additional evidence, but none replaces the
testbed example and assertion. A change with no public feature can state that
the testbed requirement does not apply and identify the internal-only scope.
Do not exempt a public feature because its API is compile-time, because it has
no convenient HTTP endpoint, or because its example is deferred. Adapt the
testbed's application and maintained runner to exercise the actual contract.

During review, trace the testbed example from the public API through its
registration and runtime path to the scenario's independent expected result.
Run the affected scenario through [NeoHaskell tests](../neohaskell-test/SKILL.md)
against the PR revision. Report the example, assertion, commands, revision,
and result. A missing or skipped required run is incomplete.

For framework export, marker or generated-API changes, inventory affected uses in
`neo/starter/` and `testbed/` before implementation. Migrate those consumers in
the same PR. Compare every affected example with the resulting public API and
marker output during review. Remove redundant generated defaults, unused
derivations and stale imports. Retain each capability only when an actual
framework constraint or example operation needs it under the
[application example rules](../neohaskell-code-guidelines/SKILL.md#application-examples).
Trace registration and execution constraints as well as the type's own class.
Preserve custom instances and business logic. Update the marker's public
documentation when its generated contract changes.

Keep the starter, testbed and consumer fixtures in the
[NeoHaskell application dialect](../neohaskell-code-guidelines/SKILL.md#application-examples).
Maintain their freshness through this implementation and review work. Use real
builds and runtime tests to verify them. Do not add source-parsing checks solely
to police example freshness. Compilation alone cannot establish idiomatic
examples because the markers preserve existing instances.

Verify the generated starter and the affected testbed behavior against the
same PR source. Use [NeoHaskell tests](../neohaskell-test/SKILL.md) for testbed
entrypoints and focused framework suites. Record the tested source revision,
checks run and any unavailable coverage. A skipped required check is incomplete.

## Generated project contract

Build the packaged CLI and test a fresh project at the committed source revision. Run these commands from the repository root.

```sh
neo_path=$(nix build .#neo --no-link --print-out-paths)
sh infra/cicd/smoke-consumer.sh "$neo_path/bin/neo" "$PWD" "$(git rev-parse HEAD)"
```

Record the tested revision and the result of generation, build, tests and HTTP startup. Follow the [CI/CD commands](../../../infra/cicd/README.md) for release and current candidate installation checks. The [CI workflow](../../../.github/workflows/ci.yml) owns IDE bundle freshness. Rebuild the lockfile install in `neo/assets/ide` and compare the temporary build output with its committed `dist` directory.

## Source-owned agent guidance

Before opening a PR that changes a consumer-facing framework contract, generated
CLI behavior, or `docs/agent/`, compare the changed source with the private
capability registry and published topic pages. Read the maintained implementation behind each
affected claim. Update stale pages, examples, scenarios, and review records.
For each affected capability, report the updated page or explain why its guide
still matches the source. Review explanatory fragments against their cited
source; compilation cannot prove prose claims.

Follow [Agent guide authoring](../agent-guide-authoring/SKILL.md) for the
published pages. Keep implementation paths and required checks in this skill's
private policy at `references/agent-docs-policy.json`. Keep review receipts in
the ignored `.agents-state/neohaskell-consumer-verification/agent-docs-reviews.json`
of the current worktree.

Before `--verify-evidence`, complete the
[service-suite PostgreSQL setup](../neohaskell-test/SKILL.md#prepare-postgresql-for-service-suites).
Use an owned disposable instance at `localhost:5432`, with the `neohaskell`
database and a `neohaskell` role with password `neohaskell` and database creation
permission. Create a separate disposable file-state database and export
`FILE_UPLOAD_TEST_DB` for the entire guide command. The fixture rejects an unset
name or `neohaskell`. Other service specs still use the `neohaskell` database.
Keep `PGOPTIONS` unset so the testbed can use its fresh databases.

Run the local corpus check from the repository root inside the pinned Nix shell:

```sh
nix develop --command .agents/skills/neohaskell-consumer-verification/scripts/agent-docs-check
nix develop --command .agents/skills/neohaskell-consumer-verification/scripts/agent-docs-check --verify-evidence
```

The gate validates the published `docs/agent/manifest.json` page inventory,
local links, and the private capability policy at
`references/agent-docs-policy.json`. Each mapped capability retains a
source file and maintained Hurl scenario in that policy. Add a capability and
page mapping when a new public feature changes the generated application guide.
The gate preserves its baseline capabilities and accepts new mappings with
valid evidence. It checks that mapped source and scenario paths exist and that
the scenario has a request and assertions. It cannot tell whether that scenario
exercises the public feature. An independent verifier must trace the feature's
public API through the testbed application and run the relevant maintained
assertion before accepting a public-feature PR. A passing guide check does not
replace that verification. The gate rejects
framework repository paths in published guidance. It compiles every runnable
Haskell fence with `markdown-unlit`
against the checkout's core, integration, runtime and file upload libraries. Use `haskell
ignore` only for fragments that need surrounding application definitions.
Declare each such fragment and its owning source in the policy.

A fresh checkout has no review receipts. The default and `--structure-only`
checks fail until the current worktree has reviewed every ignored fragment.
Run `agent-docs-check --prepare-reviews` to create a local draft with the
current revision, worktree path, fragment hashes, and source hashes. Read each
declared source and fragment, then fill its empty `reason` with the concrete
review finding. Preparing a draft alone never
passes the gate. A new commit, changed fragment, changed source, or another
worktree invalidates the receipt. Regenerate and review after the final commit.

`--structure-only` provides quick feedback but does not compile examples.
Run the default check on the checked-out PR revision for each affected PR.
For a corpus-wide change or a change to the capability policy, run
`--verify-evidence` with PostgreSQL available. It also runs the
service and auth specs, the maintained Hurl testbed, and the generated-project
contract. For a narrower runtime change, run the affected maintained scenario
or suite and record the command and result in the PR. Use a fresh PostgreSQL
database for repeated local evidence runs. The testbed retains events across
runs and uses in-memory query projections. Run the full guide check in the host
Nix shell or on a Linux Actions runner at the same revision. Keep it pending
if the local environment cannot complete it. `--structure-only`, a prepared
draft, and a resource-limited failure are not passing acceptance evidence.

If you change the corpus validator, run its local cases with
`python3 .agents/skills/neohaskell-consumer-verification/tests/test_agent_docs_check_cases.py`.
