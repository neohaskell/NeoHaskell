---
group: platform
component: Framework
impact: breaking
category: Breaking changes
---

## Summary

Applications can now choose their storage, transport and media libraries separately. A project that uses only HTTP integrations no longer needs the PDF and video tools. Existing applications that import these features through the core package need to update their dependencies and imports.

## Migration

For generated projects, first pin `neo-version` in `neo.json` to the full commit SHA of a framework revision that includes the new package directories. Earlier revisions lack the directories the new templates use. Then update the dependencies in `neo.json`. For hand-written Cabal projects, replace `nhcore:launcher` with `nh-launcher`. Keep `nhcore` for `Core`. Add `nh-runtime` for the event model and `nh-transport-web` for the Web server. Import `Service.EventModel.Authoring` for model declarations and `Transport.Web qualified as Web` for Web settings.

Replace `withTransport WebTransport.server` with `Web.attach Web.server` on the application. Keep the name and Features in the Event Model. Move the runtime settings to a separate value.

Before, the model selected the deployment.

```haskell
appEventModel = eventModel do
  appName "Counter"
  withConfig @StarterConfig
  withEventStore inMemory
  withCapabilities (Web.attach Web.server)
  features counterFlow
```

After, two applications can share the same model. Import `Application (Application)` and `Application qualified`. Import `Service.EventStore.Postgres (PostgresEventStore)` and `Service.EventStore.Postgres qualified as Postgres`. Import `Transport.Cli qualified as Cli`. Add `nh-event-store-postgres` and `nh-transport-cli` for the additional backends.

```haskell
appEventModel = eventModel do
  appName "Counter"
  features counterFlow

webApplication :: Application
webApplication =
  Application.fromEventModel appEventModel
    |> Application.withConfig @StarterConfig
    |> Postgres.attach makePostgresConfig
    |> Web.withPortFromConfig @StarterConfig (.httpPort)
    |> Web.attach Web.server

cliApplication :: Application
cliApplication =
  Application.fromEventModel appEventModel
    |> Application.withEventStore Application.inMemory
    |> Cli.attach Cli.cli
```

Supply your own `makePostgresConfig :: StarterConfig -> PostgresEventStore`. To preserve the starter's original storage, use the CLI example's in-memory setting in the Web application too. Keep existing storage, port and host choices when upgrading. Apply `Web.withPort` or `Web.withHost` for fixed overrides. Use `Mcp.attach` for MCP and `Application.withTransport` for custom transports. Web options such as `Web.withCors` do not register a server.

Import `Application.Launcher qualified as Launcher` in the executable and run `webApplication |> Launcher.run |> Task.runOrPanic` or choose the CLI application. Use `EventModel.validate appEventModel` for inspection and rules. Replace `EventModel.toApplication` with `Application.assemble` on the configured application and handle validation errors.

Apply `Service.QueryObjectStore.Postgres.attach` to the application to select PostgreSQL query storage. Assembly applies settings in order before registering the model's queries. Move secret storage and dispatcher settings to `Application.withSecretStore` and `Application.withDispatcherConfig`. Keep `Web.withOAuth2StateKey` before `Web.withOAuth2Provider`. Move `outboundLifecycle` out of the Slice and use `Application.withOutboundLifecycle @Config @Entity makeWorker`.

For typed adapters, import `Service.Integration qualified as Integration` and use `Integration.attach @Request` on the application. Keep registration order.

Add `nh-integration-pdf` for PDF extraction or `nh-integration-video` for audio extraction. Keep any custom tool paths. For uploads, add `nh-file-upload` and `nh-file-upload-web`. Import `FileUpload qualified` and apply `FileUpload.attach` to the application. For PostgreSQL file state, use `FileUpload.attachUsing` with the state store opener. Add `nh-file-upload-s3` if you use S3.

Add a direct dependency for each provider your app imports. `nhintegrations` supplies `Integration.Http`. The provider packages are `nh-integration-acs`, `nh-integration-audio-transcribe`, `nh-integration-azure-ai`, `nh-integration-brevo`, `nh-integration-command-router`, `nh-integration-ocr-ai`, `nh-integration-openrouter`, and `nh-integration-oura`. For example, add `"hackage:nh-integration-brevo": "*"` under `dependencies` in `neo.json` to select Brevo from the pinned framework source. In a hand-written project, add the package to the importing component's `build-depends` and use the same source revision as the other NeoHaskell packages.

Replace `import Integration.Agent qualified as Agent` with `import Integration.CommandRouter qualified`. Use `CommandRouter.route` where the app used `Agent.agent` and `CommandRouter.commandTool` where it used `Agent.commandTool`. Keep the tool list, model, and callback arguments.

### Verify

Run `neo build` and `neo test`. Start the app with `neo run` and check its configured port and storage operations.

## Agent prompt

```text
Check my NeoHaskell app for old core and integration imports. For generated projects, pin neo-version in neo.json to a full framework commit SHA that contains the new package directories before using the new templates or updating dependencies. Earlier revisions lack those directories. For manual projects, update the Cabal dependencies. Replace nhcore:launcher with nh-launcher. For Web apps add nh-runtime and nh-transport-web, import Service.EventModel.Authoring and Transport.Web qualified as Web, leave names and Features in the model and configure Application.fromEventModel with Web.attach Web.server and Web.withPort p. Launch the configured value with Application.Launcher.run. Use FileUpload.attach or FileUpload.attachUsing for uploads and Integration.attach for typed integrations. Keep existing port, auth settings and OAuth2 registration order. Add each imported provider or media integration as its own dependency. Keep nhintegrations for Integration.Http. For Integration.Agent, add nh-integration-command-router, import Integration.CommandRouter qualified, and use CommandRouter.route and CommandRouter.commandTool with the existing arguments. Preserve storage choices, tool overrides and tests. Run neo build and neo test. Report edits, results and any unresolved imports.
```
