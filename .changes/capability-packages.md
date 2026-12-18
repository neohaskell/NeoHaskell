---
group: platform
component: Framework
impact: breaking
category: Breaking changes
---

## Summary

Applications can now choose their storage, transport and media libraries separately. A project that uses only HTTP integrations no longer needs the PDF and video tools. Existing applications that import these features through the core package need to update their dependencies and imports.

## Migration

For generated projects, update the dependencies in `neo.json`. For hand-written Cabal projects, replace `nhcore:launcher` with `nh-launcher`. Keep `nhcore` for `Core`. Add `nh-runtime` for the event model and `nh-transport-web` for the Web server. Import `Service.EventModel.Authoring` for model declarations and `Transport.Web qualified as Web` for Web settings.

Replace `withTransport WebTransport.server` with `withCapabilities (Web.attach Web.server)` and `withPort 8080` with `withCapabilities (Web.withPort 8080)`. Keep your current port. Apply the same pattern to authentication and OAuth2 settings. Register the state key before the provider.

Use `Transport.Cli qualified as Cli` and `Transport.Mcp qualified as Mcp` for CLI and MCP. Register them with `withCapabilities (Cli.attach Cli.cli)` or `withCapabilities (Mcp.attach transport)`. Keep `withTransport` for custom transports. Web options such as `Web.withCors` do not register a server.

Import `Service.EventStore.Postgres` and `Service.QueryObjectStore.Postgres` under distinct names. Pass the event store factory or the query store configuration to the corresponding `attach` through `withCapabilities`. Select query storage before registering query Features.

For typed adapters, import `Service.Integration qualified as Adapter` and replace `withIntegration @Request` with `withCapabilities (Adapter.attach @Request)`. Keep the registration order. When building an `Application` directly, apply the same builders without `withCapabilities`.

Add `nh-integration-pdf` for PDF extraction or `nh-integration-video` for audio extraction. Keep any custom tool paths. For uploads, add `nh-file-upload` and `nh-file-upload-web`. Import `FileUpload qualified` and apply `FileUpload.attach` through `withCapabilities` in the model. For PostgreSQL file state, use `FileUpload.attachUsing` with the state store opener. Add `nh-file-upload-s3` if you use S3.

### Verify

Run `neo build` and `neo test`. Start the app with `neo run` and check its configured port and storage operations.

## Agent prompt

```text
Check my NeoHaskell app for old core and integration imports. Update neo.json for generated projects or the Cabal dependencies for manual projects. Replace nhcore:launcher with nh-launcher. For Web apps add nh-runtime and nh-transport-web, import Service.EventModel.Authoring and Transport.Web qualified as Web, use withCapabilities (Web.attach Web.server) for Web registration and replace withPort p with withCapabilities (Web.withPort p). Use FileUpload.attach or FileUpload.attachUsing for uploads and Adapter.attach for typed integrations. Keep existing port, auth settings and OAuth2 registration order. Add nh-integration-pdf or nh-integration-video only for the corresponding imports. Preserve storage choices, tool overrides and tests. Run neo build and neo test. Report edits, results and any unresolved imports.
```
