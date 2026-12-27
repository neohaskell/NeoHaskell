# Reusable side effects

Use an outbound integration to react to an accepted domain event. The application handler constructs an `Integration.Outbound`. An integration package converts a configuration record into an executable `Integration.Action` through `ToAction`. The runtime executes that action and dispatches any resulting command.

## Choose an integration package

Use `nhintegrations` for `Integration.Http`. For a built-in provider or media operation, add the package that supplies your import.

| Import | Cabal package |
| --- | --- |
| `Integration.Acs` | `nh-integration-acs` |
| `Integration.Audio.Transcribe` | `nh-integration-audio-transcribe` |
| `Integration.AzureAI` | `nh-integration-azure-ai` |
| `Integration.Brevo` | `nh-integration-brevo` |
| `Integration.CommandRouter` | `nh-integration-command-router` |
| `Integration.Ocr.Ai` | `nh-integration-ocr-ai` |
| `Integration.OpenRouter` | `nh-integration-openrouter` |
| `Integration.Oura` | `nh-integration-oura` |
| `Integration.Pdf.ExtractText` | `nh-integration-pdf` |
| `Integration.Video.ExtractAudio` | `nh-integration-video` |

For example, to import `Integration.Brevo` in a generated app, select a framework revision that includes `nh-integration-brevo`. Add `"hackage:nh-integration-brevo": "*"` under `dependencies` in `neo.json`. This adds a Cabal dependency on the package from the framework source selected by `neo-version`. In a hand-written Cabal project, add `nh-integration-brevo` to `build-depends` for the component that imports it and make that package available from the same framework revision. Run `neo build` and `neo test` after updating a generated project.

To migrate `Integration.Agent`, depend on `nh-integration-command-router` and use `import Integration.CommandRouter qualified`. Replace `Agent.agent` with `CommandRouter.route` and use `CommandRouter.commandTool` for the same tool declarations. Keep the existing arguments, including the tool list, model, and error callback.

## A reusable HTTP operation

The data shape is a delivery configuration parameterized by its result command. The package owns endpoint construction and transport settings. The application supplies domain callbacks. This explanatory fragment needs imports, extensions, and a package module.

```haskell ignore
data Delivery command = Delivery
	{ destination :: Text
	, payload :: Json.Value
	, onDelivered :: command
	, onFailed :: Text -> command
	}

instance
	(Json.ToJSON command, KnownSymbol (NameOf command)) =>
	Integration.ToAction (Delivery command)
	where
	toAction delivery =
		Integration.toAction Http.Request
			{ method = Http.POST
			, url = delivery.destination
			, headers = []
			, body = Http.json delivery.payload
			, onSuccess = \_response -> delivery.onDelivered
			, onError = Just delivery.onFailed
			, auth = Http.Bearer "${DELIVERY_API_TOKEN}"
			, retry = Http.defaultRetry
			, timeoutSeconds = 30
			}
```

`Http` here names `Integration.Http`. Its `Request command` record supports a method, URL, headers, body, success callback, optional error callback, authentication, retry settings, and timeout. `onSuccess` and `onError` return the same command type. A sum type can represent both outcomes.

Use `Http.json`, `Http.form`, `Http.raw`, or `Http.noBody` for the body. Authentication supports `NoAuth`, `Bearer`, `Basic`, and `ApiKey`. URL, header values, and authentication values support runtime `${VARIABLE}` expansion.

For operations beyond HTTP configuration, implement `toAction` with `Integration.action`. The action receives `ActionContext` and returns a `Task IntegrationError (Maybe CommandPayload)`. Use `Integration.emitCommand` for a result command and `Integration.noCommand` for no command.

## Application wiring

Define a handler type and its `EntityOf` equation. Write `handleEvent :: Entity -> Payload -> Integration.Outbound` before `outboundIntegration ''Handler`. The payload needs an `EventVariantOf` mapping to the entity's stored event type. `deriveEntityEvents` generates that mapping for listed payloads. The runtime calls this handler only when the stored event contains its payload. Return `Integration.batch [Integration.outbound delivery]` to run the effect.

For an existing handler that still takes the full event type, add `import Service.OutboundIntegration.TH (outboundIntegrationFullEvent)` to its module and replace its marker with `outboundIntegrationFullEvent ''Handler`. This explicit compatibility path still sends every event to that handler. Move one event case into a concrete payload handler when you want payload-specific dispatch. For a handwritten event sum, define an `EventVariantOf` mapping for the payload without changing the stored event JSON.

For a model-backed application, declare an outbound Slice with `outboundIntegration @Handler`, one `onEvent @Payload`, and each callback's `triggersCommand @Command do { onTargetEntity @Entity }`. Declare each callback command in its own state-change Slice with `entity @Entity` and `command @Command`. Application assembly registers the handler and commands from those Slices. See [source-local Event Models](event-model.md) for the full declaration order. The callbacks need `Json.ToJSON` and `NameOf` to form command payloads. Their handlers still need valid routing and decisions.

For a legacy application using `Service.Application qualified as Application`, keep `Application.withOutbound @Handler` and register callback commands in their owning services. These manual registrations remain supported and are not deprecated.

Keep networking outside `decide` and `update`. The command decision describes domain changes. The outbound action performs the remote effect after an event.

## Server-created files

Use [server-created files](advanced-file-storage.md) when an integration produces a PDF or another retained document.

## Inbound workers with more than one command

Use [typed inbound workers](advanced-typed-inbound.md) when one worker emits commands to more than one entity.

## Retries and result validation

Treat a retried remote operation as repeatable work. Use a provider-supported idempotency key when duplicate requests would cause duplicate effects. The HTTP executor has retry behavior and the dispatcher separately owns action execution. Neither establishes a transaction with the remote service.

Validate response status and payload before treating an HTTP response as a domain success. The current executor sends an `Ok response` to `onSuccess`; that callback name alone is not a domain guarantee. A malformed payload must become an explicit domain failure rather than a fabricated identifier.

## The separate adapter API

`Service.Integration.Adapter.Integration request` defines associated `Response request`, `runReal`, and `runFake`. Import `Service.Integration qualified as Integration` and apply `Integration.attach @Request` to the application to register the adapter for typed dispatch. Real, fake, and hybrid selection use application arguments such as `--integrations=fake`. Hybrid mode names fakes with `--fake=TypeName`.

Calling `Integration.attach` does not replace the `ToAction` implementation for `Http.Request`. The built-in HTTP `ToAction` executes its HTTP path directly. Choose the owning API when designing a reusable package.

To test a reusable HTTP effect, send requests to a deterministic fake endpoint. Assert the outbound payload and idempotency key, repeat the request, and check the resulting command and domain state. Test a rejected response as a domain failure.
