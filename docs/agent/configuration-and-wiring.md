# Configuration and wiring

`Service.EventModel.Authoring` describes an application's name and Features. Use `Application.fromEventModel` to choose how to run it. The launcher validates the declaration, loads configuration, creates runtime resources and cleans them up when the application stops.

## Typed configuration

In the configuration module import `Core` and `Config`. Use `defineConfig` to generate a record, its parser and its `Has...` constraint. Use `field @Type` to declare each field, `doc` for its help text, and either `defaultsTo` or `required` for its value. Field modifiers add defaults, environment names, command line flags, documentation, and secret handling.

Startup loads `.env` before parsing configuration. Values take precedence in this order: command line, process environment, `.env`, then default.

Use `secret` for credential fields so their display is redacted. Secret marking does not choose persistent credential storage. OAuth2 tokens belong in a [SecretStore](advanced-oauth2.md).

After startup loads the registered type, `Config.get @StarterConfig` reads it synchronously. An early read or a different type causes a panic. For code that can run before startup, use `Config.getSafe @StarterConfig |> Task.asResult`. Handle `Err Config.NotInitialized`, `Err (Config.TypeMismatch expected actual)`, or `Ok config`.

An integration that requires `?config` needs a local binding. Enable `ImplicitParams` and use `let ?config = config` with the loaded record or a test fixture. The record must provide the fields the integration requires.

## Factories and registration order

Import `Application (Application)`, `Application qualified`, `Service.EventModel.Authoring` and `Transport.Web qualified as Web`. This example also imports the Counter Feature and `StarterConfig` with its fields.

```haskell ignore
appEventModel :: EventModel
appEventModel = eventModel do
  appName "Counter"
  features do
    counterFlow


application :: Application
application =
  Application.fromEventModel appEventModel
    |> Application.withConfig @StarterConfig
    |> Web.withPortFromConfig @StarterConfig (.httpPort)
    |> Application.withEventStore Application.inMemory
    |> Web.attach Web.server
```

In the launcher import `Application.Launcher qualified as Launcher` and run `application |> Launcher.run |> Task.runOrPanic`. A static store configuration can be supplied directly. For a store selected from configuration, supply a factory whose argument is the registered configuration type.

Use `Web.withHost` and `Web.withPort` to override `Web.host` and `Web.port` on the registered Web transport, regardless of order relative to `Web.attach`. Omitting either override preserves the transport's own field, and invalid static values fail before startup acquires external resources. Read [transports](transports.md#web) for accepted host and port forms.

Apply `Web.withAuth`, `Web.withAuthOverrides`, `Web.withCors`, `Web.withHealthCheck` and `Web.withOAuth2Provider` to the application. These builders, `Application.withSecretStore` and `FileUpload.attach` take factories that can use the loaded configuration. Register `Web.withOAuth2StateKey` before `Web.withOAuth2Provider`. Use `Web.withoutHealthCheck` to disable the default health route or `Web.useReadinessEndpoint` to enable readiness.

`Application.assemble` rejects duplicate `Application.withConfig` registrations. It installs the parser first, applies settings in order and then registers the model's Slices. Queries capture the store selected by `Application.withQueryObjectStore` at registration. See [storage](storage.md), [authorization](authorization.md), [external OAuth2](advanced-oauth2.md) and [side effects](advanced-side-effects.md).

For Postgres, supply the record fields listed in [storage](storage.md). Start from `(def :: PostgresEventStore)` to inherit pool and TLS defaults.
