# Configuration and wiring

`eventModel` from `Service.EventModel.Authoring` assembles configuration, stores, services, queries, transports, and integrations from one named model. `EventModel.run` validates it, loads configuration, creates runtime resources, and cleans them up when the application stops. Existing direct `Application` assembly remains available.

## Typed configuration

In the configuration module import `Core` and `Config`. Use `defineConfig` to generate a record, its parser and its `Has...` constraint. Use `field @Type` to declare each field, `doc` for its help text, and either `defaultsTo` or `required` for its value. Field modifiers add defaults, environment names, command line flags, documentation, and secret handling.

Startup loads `.env` before parsing configuration. Values take precedence in this order: command line, process environment, `.env`, then default.

Use `secret` for credential fields so their display is redacted. Secret marking does not choose persistent credential storage. OAuth2 tokens belong in a [SecretStore](advanced-oauth2.md).

## Factories and registration order

Import `Service.EventModel.Authoring`, `Service.Transport.Web qualified as WebTransport` and `Service.Transport.Web.Application qualified as WebApp`. This example also imports the Counter Feature and `StarterConfig` with its fields.

```haskell ignore
appEventModel :: EventModel
appEventModel = eventModel do
  appName "Counter"
  withConfig @StarterConfig
  withCapabilities (WebApp.withPortFromConfig @StarterConfig (.httpPort))
  withEventStore inMemory
  WebApp.withTransport WebTransport.server
  features do
    counterFlow
```

In the launcher import `Service.EventModel.Launcher qualified as EventModel` and run `appEventModel |> EventModel.run |> Task.runOrPanic`. A static store configuration can be supplied directly. For a store selected from configuration, supply a factory whose argument is the registered configuration type.

Use `withCapabilities` with `WebApp.withHost` and `WebApp.withPort` to override `WebTransport.host` and `WebTransport.port` on the registered Web transport, regardless of order relative to `WebApp.withTransport`. For direct `Application` assembly, apply the same builders directly. Omitting either override preserves the transport's own field, and invalid static values fail before startup acquires external resources. Read [transports](transports.md#web) for accepted host and port forms.

Use `withCapabilities` for Web settings such as `WebApp.withAuth`, `WebApp.withAuthOverrides`, `WebApp.withCors`, `WebApp.withHealthCheck` and `WebApp.withOAuth2Provider`. These builders, `withSecretStore` and the file upload builder take configuration-dependent factories. `withFileUpload` is also polymorphic over any `BlobStoreConfig` backend such as `LocalBlobStoreConfig` or `S3Config`. `withIntegration @Request` registers a typed adapter. `WebApp.withoutHealthCheck` disables the default health route, and `WebApp.useReadinessEndpoint` enables the readiness route. `withQueryObjectStore` takes a concrete configuration value and captures the choice when `withQuery` runs. Use the named Event Model builders for configuration so model validation owns duplicate config registration and Slice declarations own runtime components. Read [storage](storage.md), [authorization](authorization.md), [external OAuth2](advanced-oauth2.md), and [side effects](advanced-side-effects.md) for those features.

Configure stores before query Features. Configure `WebApp.withOAuth2StateKey` before `WebApp.withOAuth2Provider`. Validation rejects a second configuration registration before starting the application.

For Postgres, supply the record fields listed in [storage](storage.md). Start from `(def :: PostgresEventStore)` to inherit pool and TLS defaults.
