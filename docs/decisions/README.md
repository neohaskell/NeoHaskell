# Architecture Decision Records (ADRs)

This directory contains Architecture Decision Records for the NeoHaskell project.

## What are ADRs?

ADRs document significant architectural decisions made during the development of NeoHaskell. Each ADR captures:

- **Context**: Why we needed to make this decision
- **Decision**: What we decided and the reasoning
- **Consequences**: What changes as a result (both positive and negative)

## ADR Index

| ADR                                           | Title                           | Status   |
| --------------------------------------------- | ------------------------------- | -------- |
| [0001](0001-initial-architecture-baseline.md) | Initial Architecture Baseline   | Accepted |
| [0002](0002-webapi-adapter-architecture.md)   | WebAPI Adapter Architecture     | Accepted |
| [0003](0003-command-abstraction-and-flow.md)  | Command Abstraction and Flow    | Accepted |
| [0004](0004-eventstore-abstraction.md)        | EventStore Abstraction          | Accepted |
| [0005](0005-service-module-reorganization.md) | Service Module Reorganization   | Accepted |
| [0006](0006-entity-snapshot-cache.md)         | Entity Snapshot Cache           | Accepted |
| [0007](0007-queries-read-models.md)           | Queries (Read Models)           | Accepted |
| [0008](0008-integration-pattern.md)           | Integration Pattern             | Accepted |
| [0009](0009-jwt-authentication-middleware.md) | JWT Authentication Middleware   | Accepted |
| [0010](0010-oauth2-provider-architecture.md)  | OAuth2 Provider Integration     | Accepted |
| [0011](0011-file-upload-architecture.md)      | File Upload Architecture        | Accepted |
| [0012](0012-postgres-file-state-store.md)     | PostgreSQL FileStateStore       | Accepted |
| [0013](0013-automatic-schema-generation.md)   | Automatic Schema Generation     | Accepted |
| [0014](0014-webtransport-openapi-integration.md) | WebTransport OpenAPI Integration | Accepted |
| [0015](0015-http-outbound-integration.md) | HTTP Outbound Integration | Accepted |
| [0016](0016-redacted-type-for-sensitive-data.md) | Redacted Type for Sensitive Data | Accepted |
| [0017](0017-toschema-auto-derivation-in-command-th.md) | ToSchema Auto-Derivation in Command TH | Accepted |
| [0018](0018-http-localhost-exception-for-oauth2-discovery.md) | HTTP Localhost Exception for OAuth2 Discovery | Accepted |
| [0019](0019-webtransport-request-body-size-coordination.md) | WebTransport Request Body Size Coordination | Accepted |
| [0020](0020-openapi-grouping-and-complete-endpoints.md) | OpenAPI Grouping and Complete Endpoint Coverage | Accepted |
| [0021](0021-declarative-config-dsl.md) | Declarative Config DSL | Accepted |
| [0022](0022-decimal-type.md) | Decimal Type for Financial Calculations | Accepted |
| [0023](0023-ai-pdf-transcription.md) | AI-Powered OCR via Multimodal Models | Accepted |
| [0024](0024-cors-support.md) | CORS Support for WebTransport | Accepted |
| [0025](0025-auto-health-endpoint.md) | Auto Health Endpoint for WebTransport Apps | Accepted |
| [0026](0026-line-buffering-for-containerized-deployments.md) | Line Buffering for Containerized Deployments | Accepted |
| [0027](0027-postgres-pool-health.md) | PostgreSQL Pool Health for Serverless Databases | Accepted |
| [0028](0028-structured-logging.md) | Structured Logging with fast-logger | Accepted |
| [0029](0029-worker-crash-recovery.md) | Worker Crash Recovery for Outbound Integrations | Accepted |
| [0030](0030-configurable-dispatcher-config.md) | Configurable Dispatcher Config | Accepted |
| [0031](0031-token-query-param-oauth2.md) | Token Query Parameter for OAuth2 Browser Redirects | Accepted |
| [0032](0032-simple-event-store.md) | SimpleEventStore with Optional JSONL Persistence | Accepted |
| [0033](0033-config-dependent-oauth2-provider.md) | Config-Dependent OAuth2 Provider Factory | Accepted |
| [0034](0034-cli-transport.md) | CliTransport — Command-Line Interface Transport | Accepted |
| [0035](0035-config-dependent-application-builders.md) | Config-Dependent Application Builder Functions | Accepted |
| [0036](0036-wave1-security-hardening.md) | Wave 1 Security Hardening | Accepted |
| [0037](0037-postgres-listen-keepalive-reconnect.md) | PostgreSQL LISTEN Connection Keepalive and Reconnection | Accepted |
| [0038](0038-fix-flaky-subscription-test.md) | Fix Flaky Subscription Test Ordering Assertion | Accepted |
| [0039](0039-fix-listen-notify-connection-leak.md) | Fix LISTEN/NOTIFY Connection Leak in Test Teardown | Accepted |
| [0040](0040-neoql-mvp.md) | NeoQL MVP — Field Access and Equality Filtering | Accepted |
| [0041](0041-audio-transcription-integration.md) | Audio Transcription Integration via Multimodal Models | Accepted |
| [0042](0042-parser-library.md) | Parser Library — Beginner-Friendly megaparsec Wrapper | Accepted |
| [0043](0043-neohaskell-comment-syntax-parsing.md) | NeoHaskell Comment Syntax Parsing | Historical |
| [0044](0044-layout-library.md) | Layout Library — Beginner-Friendly prettyprinter Wrapper | Accepted |
| [0045](0045-integration-agent.md) | Integration.Agent — Provider-Agnostic AI Agent via Tool Calling | Accepted |
| [0046](0046-function-syntax-fun-keyword.md) | Function Syntax — `fun` Keyword Parsing and Transpilation | Historical |
| [0047](0047-eventvariantof-typeclass.md) | EventVariantOf Typeclass for Type-Safe Event Variant Wrapping | Accepted |
| [0048](0048-file-upload-content-deduplication.md) | File Upload Content Deduplication via SHA-256 | Accepted |
| [0049](0049-outboundintegration-typeclass-dispatch-generation.md) | OutboundIntegration Typeclass with Typed Event Dispatch | Accepted |
| [0050](0050-internal-command-transport.md) | Internal Command Transport | Accepted |
| [0051](0051-query-pagination-result-limits.md) | Query Pagination and Result Limits | Accepted |
| [0052](0052-mcp-stdio-transport.md) | McpTransport — MCP STDIO Transport for AI Assistant Integration | Accepted |
| [0053](0053-openapi-query-pagination-schema.md) | OpenAPI Query Pagination Schema | Accepted |
| [0054](0054-multi-tenant-command-query-support.md) | Multi-Tenant Support for Commands and Queries | Accepted |
| [0055](0055-declarative-integrations-with-fakes.md) | Declarative Integrations with Real/Fake Parity | Proposed |
| [0056](0056-request-context-timestamp-as-datetime.md) | Retype `RequestContext.timestamp` as `DateTime` | Proposed |
| [0057](0057-th-marker-boilerplate.md) | Fold JSON + `deriving` boilerplate into `command`, `event`, `deriveQuery` | Accepted |
| [0058](0058-per-command-auth-options.md) | Per-Command Access Control via `canAccess` | Proposed |
| [0059](0059-async-query-rebuild-with-persistent-checkpoints.md) | Async Query Rebuild with Persistent Checkpoints | Proposed |
| [0060](0060-postgres-pool-budget.md) | Explicit Postgres Connection-Pool Budget for Flexible Server B1ms | Proposed |
| [0061](0061-listener-reconnect-catchup.md) | Replay from Last globalPosition on LISTEN/NOTIFY Listener Reconnect | Proposed |
| [0062](0062-shared-connection-settings-builder.md) | Single Shared Postgres Connection-Settings Builder | Proposed |
| [0063](0063-per-stream-subscription-connection-release.md) | Release Per-Stream Subscription Connections on Unsubscribe | Proposed |
| [0064](0064-optional-sslmode-tls-hardening.md) | Optional `sslmode` TLS Hardening for Postgres Connections | Proposed |
| [0065](0065-acs-email-integration.md) | Azure Communication Services Email Integration | Proposed |
| [0066](0066-two-database-api-search.md) | Two-database API search (`./dev api`) | Accepted |
| [0067](0067-contract-delta-spec-gate.md) | Contract-delta spec gate and resumable draft-PR flow | Accepted |
| [0068](0068-failure-asset-delta-and-learning-loop.md) | Failure→asset-delta protocol and the learning loop | Accepted |
| [0069](0069-security-reviews-are-local.md) | Security design-review records are local-only, never pushed | Accepted |
| [0070](0070-maintainer-codemap-regeneration.md) | Maintainer-triggered codemap regeneration onto a contributor PR | Accepted |
| [0071](0071-thread-query-name-through-query-object-store.md) | Thread the query name through the QueryObjectStore factory | Accepted |
| [0072](0072-neo-cutover-and-onboarding-slo.md) | Historical Neo CLI cutover and clean-machine onboarding SLO | Historical |
| [0073](0073-deterministic-uuid-v5.md) | Deterministic UUID v5 as a Core primitive and a Decision combinator | Implemented |
| [0074](0074-dependabot-auto-merge.md) | Dependabot patch/minor auto-merges; majors stop for a human | Accepted |
| [0075](0075-change-process-v2.md) | Change process v2: five coarse steps, one human gate, verified auto-merge | Superseded |
| [0076](0076-restore-resumable-change-pipeline.md) | Restore the resumable contract-delta change pipeline | Implemented |
| [0077](0077-local-release-notes-and-main-publication.md) | Local release notes and coordinated publication from main | Implemented |
| [0078](0078-documentation-image-zoom.md) | Documentation Image Zoom | Accepted |
| [0079](0079-configurable-web-bind-host-and-port.md) | Configurable web bind host and port | Accepted |
| [0080](0080-bounded-subprocess-lifecycle.md) | Preserve subprocess output while owning its lifecycle | Proposed |
| [0081](0081-private-video-workspaces.md) | Scope temporary video files to a private workspace | Proposed |
| [0082](0082-local-oauth-test-endpoints.md) | Own local OAuth refresh-failure test endpoints | Proposed |

<!-- adr-index: this table is validated by scripts/adr-index-check (./dev adr-check,
     CI job `adr-index` in checks.yml) — every NNNN-*.md file must appear exactly
     once with a status matching its `## Status` section. -->

## Creating New ADRs

When making a significant architectural decision, create a new ADR following this format:

```markdown
# ADR-NNNN: [Title]

## Status

[Proposed | Accepted | Deprecated | Superseded by ADR-XXXX]

## Context

[Why we needed to make this decision]

## Decision

[What we decided and why]

## Consequences

[What changes as a result]
```

### Naming Convention

ADRs are numbered sequentially: `NNNN-short-description.md`

Examples:

- `0002-flatten-postgres-modules.md`
- `0003-rename-decision-to-service-decision.md`

### When to Write an ADR

Write an ADR when:

1. Renaming or restructuring modules
2. Changing the public API of `Core`
3. Adding new EventStore implementations
4. Modifying the command execution flow
5. Changing code style conventions
6. Adding significant new infrastructure

You do not need an ADR for:

- Bug fixes
- Performance improvements without API changes
- Documentation updates
- Adding new commands or entities (domain logic)

## Status Lifecycle

1. **Proposed**: ADR is under discussion
2. **Accepted**: Decision has been made and implemented
3. **Deprecated**: Decision is no longer relevant
4. **Superseded**: Replaced by a newer ADR (link to replacement)
