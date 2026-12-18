# Authorization

Inbound authentication validates who calls the application. Command and query policies decide what that caller may do. [External OAuth2 account connection](advanced-oauth2.md) is a separate feature.

## Inbound identity

Import `Service.Transport.Web.Application qualified as WebApp`. Use `EventModel.withCapabilities` to apply `WebApp.withAuth` or apply it directly to an `Application`. The builder takes a factory from application configuration to an identity provider's base URL. `WebApp.withAuthOverrides` also accepts `AuthOverrides`. Startup uses OpenID Connect discovery and starts a JWKS manager.

The identity provider must expose `/.well-known/openid-configuration` with an issuer and `jwks_uri`. Discovery and key fetches validate secure URLs. A provider that only offers external OAuth2 authorization and token endpoints does not satisfy this prerequisite.

## Commands

With authentication configured, a command without a custom `canAccess` uses `authenticatedAccess`. A `canAccess` function declared before `command` overrides that policy. An invalid Web token fails before command authorization. A missing token can reach an explicit public policy.

A Web deployment without `withAuth` supplies a trusted context that bypasses the command access gate. A generated starter project uses this configuration. Add authentication before relying on the default command policy to protect an application.

`decide` still receives `RequestContext`. Inspect `ctx.user` and the loaded entity to enforce ownership or other transition rules. Never accept an owner identifier from a request as proof of caller identity.

## Queries

A query defines both `canAccess` and `canView`. `authenticatedAccess`, `requirePermission`, and `publicAccess` apply before reads. `ownerOnly`, `tenantOnly`, and `publicView` apply to rows.

For authorization tests, use anonymous and authenticated contexts. `emptyContext` has no user and does not bypass the command gate. Reserve trusted context for the owning transport configuration.
