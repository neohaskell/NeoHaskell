---
name: tdd
description: "Use only when the user explicitly asks for TDD, a failing test, or a regression test, OR when the bug has an obvious cheap local test target."
---

# TDD Bug Fix

When fixing a bug with a clear, cheap test path, make the broken behavior executable before changing production code. The goal is a focused regression test that fails before the fix and passes after it.

Do not force a test when it would be impractical. If the available test would require broad harness setup, brittle mocks, slow end-to-end infrastructure, production-only state, vague reproduction steps, or large unrelated fixture churn, skip adding a new test and use the closest useful verification instead.
This focused-test fallback does not waive the [working testbed example](../neohaskell-consumer-verification/SKILL.md#framework-changes-include-their-consumers) required for a developed public NeoHaskell feature. Record a failing testbed observation before the fix when practical, then run the maintained assertion after the fix.

Run `nix develop --command .agents/skills/tdd/scripts/test-match <pattern> [suite]` from the repository root for a selected Hspec example, as required by [Nix Haskell tools](../nix-haskell-tools/SKILL.md). The default suite is `nhcore-test-core`. It rejects empty selections and retains a bounded transcript. Follow [Regression evidence](../regression-evidence/SKILL.md) when capturing the failing and passing observations. For broader suites, doctests or testbed checks, use [NeoHaskell tests](../neohaskell-test/SKILL.md).

## Workflow

1. **Understand the bug.** Identify the intended behavior, current behavior, affected path, and smallest observable reproduction.
2. **Choose the narrowest executable check.** Prefer the closest unit, component, integration, or regression test already used for that codepath. If no practical test path is obvious, do not create one from scratch just to satisfy the workflow.
3. **Write the failing test first.** Add the smallest focused test that would have caught the bug. The test should encode intended behavior, not mirror the current implementation. Follow the [NeoHaskell package test conventions](../neohaskell-test/SKILL.md#writing-package-tests).
4. **Run the new test before fixing.** Confirm it fails for the intended reason. If it passes or fails for an unrelated reason, correct the test or reproduction before editing the implementation.
5. **Fix the bug.** Make the smallest production change that satisfies the intended behavior while preserving nearby contracts.
6. **Rerun the regression test.** Confirm the test now passes.

## If a Failing Test Is Impractical

Use the closest executable regression check instead: a targeted script, manual reproduction command, browser automation, snapshot comparison, log assertion, or focused integration check.

Prefer no new test over a bad test. A bad test is one that mostly tests mocks, encodes current implementation details, depends on timing or unrelated global state, needs expensive infrastructure for a small fix, or would be deleted immediately after proving the fix.

## Guardrails

- Avoid tautological tests. Derive expected results independently from the contract, not by calling the implementation again or copying its logic. Assertions on test-built fixtures alone do not test the implementation. The check must fail for a plausible violation of the intended behavior.
- Do not change tests merely to match a wrong implementation.
- Do not weaken existing assertions unless the expected behavior has genuinely changed and the reason is clear.
- Keep the regression test focused on the bug. Avoid broad fixture churn or unrelated coverage expansion.
- If the bug is flaky, make the test deterministic where possible and document the signal being locked down.
- If the bug exposes a broader class of failures, first land the focused regression path, then consider additional sibling coverage.

## Final Response

Report the evidence, not just the outcome:

- Name the failing-before test or executable check and the failure it produced.
- Name the passing-after test run and any nearby validation performed.
- If failing-before evidence could not be demonstrated, state why and describe the closest regression check used instead.
