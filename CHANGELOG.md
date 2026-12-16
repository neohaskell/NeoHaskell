# Changelog

## 0.21.0 — 2026-12-15

### Breaking changes

- **Framework**: The framework supports GHC 9.10.3. If a service registers the same command name twice, the compiler now reports the duplicate. Previously the later registration could hide the earlier one. ([change](https://github.com/neohaskell/NeoHaskell/commit/d4130ca9c17c63347986b8c5306ebcedec47ca08))

### Migration from 0.20.3

#### Framework

If the compiler reports `Duplicate record field "AddItem"`, find the service that registers `Service.command @AddItem` twice. Keep one registration. When two different command types use the same name, give each a distinct name and update clients that send the renamed command.

Applications that import low-level functions such as `Record.merge` or `Record.set` directly also need changes. For a service, build the command list with `Service.command`. For an independent record that needs updates or merges, use a record library that provides those operations.

`Directory.copy` now respects the process umask when it creates destination directories. If another account needs to traverse the copied tree, create the destination directories with the required permissions before copying.

### Verify

Run `neo build` and `neo test --ci` in the application. Exercise each affected command through its existing transport and check the resulting event or state.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.20.3 to 0.21.0.
Migrate this application to the framework's unique service command names. Find duplicate Service.command registrations in the same service. Keep one registration for repeated uses of the same type. If different types share a name, identify affected clients before renaming the command. Check direct Record imports for removed large-anon operations. Preserve command behavior and run neo build, neo test --ci, and the affected dispatch scenarios. Report the registrations, client changes, and results.
```

</details>

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.20.3...neo-v0.21.0)

## 0.20.3 — 2026-12-04

### Fixed

- **Integrations**: Video audio extraction now returns playable audio within `maxOutputBytes`, including the default 25,000,000-byte limit. Long videos keep their first complete audio frames. Empty or malformed audio reaches `onError` instead of appearing successful.

Temporary media uses an owner-only folder on Linux and macOS, removed when extraction exits. Error commands no longer include temporary paths or raw ffmpeg diagnostics. This does not sandbox ffmpeg or restrict accepted media formats.

No application changes are needed. Extract a long video and check that the returned WAV plays and its byte length does not exceed your configured limit. Keep the documented dispatcher timeout above the extraction timeout. ([change](https://github.com/neohaskell/NeoHaskell/commit/c0b8beaac522e20aca94902108d721045a5ba84f))
- **CLI**: Rerunning the website install command upgrades an existing NeoHaskell installation to the published release. The installer tells you which version it installed or why it failed. It saves the latest installation and download reports under fixed names. ([change](https://github.com/neohaskell/NeoHaskell/commit/7826d7e74ae46d275c746b83b86139f65f565d07))

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.20.0...neo-v0.20.3)

## 0.20.0 — 2026-12-02

### Breaking changes

- **Framework**: Applications can now store uploaded files in S3-compatible object storage (such as AWS S3, Cloudflare R2, Backblaze B2, or MinIO) as well as on local disk through `EventModel.withFileUpload` and `Application.withFileUpload`. `FileUploadConfig` now takes a typed `blobStore` backend configuration instead of a local `blobStoreDir` text field, matching how `withEventStore` selects between `SimpleEventStore` and `PostgresEventStore`.

The new `Service.FileUpload.BlobStore.S3` module signs path-style `PUT`, `GET`, `HEAD`, and `DELETE` requests with AWS Signature Version 4 and validates endpoint URLs, bucket names, and header-bound fields at startup before sending requests. Shared upload limits (`maxFileSizeBytes`, `pendingTtlSeconds`, and `cleanupIntervalSeconds`) are validated before initializing the selected blob store, and backend errors stop startup without falling back to local disk. ([change](https://github.com/neohaskell/NeoHaskell/commit/4856dd4eeed2655d2ad65b06c07c31e2fbb926e2))

### Fixed

- **CLI**: `neo build`, `neo run`, and `neo test` keep the project's Nix shell and package plan available after garbage collection. An unchanged project can reuse its dependencies when you return to it. ([change](https://github.com/neohaskell/NeoHaskell/commit/8b5df97aca3c440a85e60fe7fbfc0c14c707b5e9))
- **CLI**: `neo update` reports which store paths it can reuse and fetches missing paths from the release caches. You can authorize repair of mismatched paths in the shared Nix store. Rerunning the update reuses completed repairs and activates the release after verification. ([change](https://github.com/neohaskell/NeoHaskell/commit/40b2b2bdca9dd77f1574cdca16618f7d7e36fdfe))

### Migration from 0.19.6

#### Framework

Apps that do not call `withFileUpload` or construct `FileUploadConfig` need no changes.

Apps that construct `FileUploadConfig` must replace the `blobStoreDir :: Text` field with `blobStore :: blobStore`, where `blobStore` implements `BlobStoreConfig` from `Service.FileUpload.BlobStore`.

To keep local filesystem storage:

1. Import `Service.FileUpload.BlobStore.Local (LocalBlobStoreConfig (..))`, and `Path qualified` when converting a dynamic `Text` path.
2. Convert your directory path to `Path` (use `[path|./uploads|]` from `Core` for a literal path or `Path.fromText config.uploadDir` for a configured `Text` path) and pass `LocalBlobStoreConfig { rootDir = ... }` in `blobStore`. Ensure the configured directory is not empty or whitespace, because startup rejects blank `rootDir` values.

Before:

```haskell
makeFileUploadConfig :: AppConfig -> FileUploadConfig
makeFileUploadConfig config =
  FileUploadConfig
    { blobStoreDir = config.uploadDir
    , stateStoreBackend = InMemoryStateStore
    , maxFileSizeBytes = 10485760
    , pendingTtlSeconds = 21600
    , cleanupIntervalSeconds = 900
    , allowedContentTypes = Nothing
    , storeOriginalFilename = True
    }
```

After (local disk):

```haskell
makeFileUploadConfig :: AppConfig -> FileUploadConfig LocalBlobStoreConfig
makeFileUploadConfig config = do
  let uploadDir = config.uploadDir
  let rootDir = case Path.fromText uploadDir of
        Just path -> path
        Nothing -> panic [fmt|Invalid upload directory path: #{uploadDir}|]
  FileUploadConfig
    { blobStore = LocalBlobStoreConfig { rootDir }
    , stateStoreBackend = InMemoryStateStore
    , maxFileSizeBytes = 10485760
    , pendingTtlSeconds = 21600
    , cleanupIntervalSeconds = 900
    , allowedContentTypes = Nothing
    , storeOriginalFilename = True
    }
```

To switch file uploads to S3-compatible storage, import `Service.FileUpload.BlobStore.S3 (S3Config (..))`, mark your secret key field with `Config.secret` in `defineConfig`, and build `FileUploadConfig S3Config`:

```haskell
makeFileUploadConfig :: AppConfig -> FileUploadConfig S3Config
makeFileUploadConfig config =
  FileUploadConfig
    { blobStore =
        S3Config
          { endpoint = config.s3Endpoint
          , bucket = config.s3Bucket
          , region = config.s3Region
          , accessKeyId = config.s3AccessKeyId
          , secretAccessKey = config.s3SecretAccessKey
          }
    , stateStoreBackend = InMemoryStateStore
    , maxFileSizeBytes = 10485760
    , pendingTtlSeconds = 21600
    , cleanupIntervalSeconds = 900
    , allowedContentTypes = Nothing
    , storeOriginalFilename = True
    }
```

The S3 bucket must already exist before starting the application, and `endpoint` must use `https://` unless the host is `127.0.0.1`, `[::1]`, or `localhost`. Because `S3Config` omits `Show` and JSON instances to keep credentials out of logs, remove any `show` or JSON serialization of `FileUploadConfig S3Config`. Existing uploaded files on local disk are not copied to S3 automatically; migrate stored objects separately if switching an existing deployment from local disk to S3.

### Verify

Build the application and run its file upload tests to confirm `POST /files/upload` and `GET /files/{fileRef}` store and return uploaded bytes. In a `neo` project, run `neo build` and `neo test --ci`. In this repository, run `nix develop --command .agents/skills/tdd/scripts/test-match "BlobStore.S3" nhcore-test-service` and, with PostgreSQL available locally, `nix develop --command .agents/skills/neohaskell-test/scripts/run-testbed --strict`.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.19.6 to 0.20.0.
Update my NeoHaskell application for the parameterized FileUploadConfig API.

1. Search the project for every use of FileUploadConfig, blobStoreDir, EventModel.withFileUpload, and Application.withFileUpload. If the project does not use file uploads, report that no changes are required.

2. Update every type signature that writes bare FileUploadConfig to include its backend parameter, such as FileUploadConfig LocalBlobStoreConfig or FileUploadConfig S3Config.

3. For each FileUploadConfig record that keeps local filesystem storage:
   - Add `import Service.FileUpload.BlobStore.Local (LocalBlobStoreConfig (..))`, plus `import Path qualified` when converting a Text variable.
   - Replace `blobStoreDir = "./uploads"` (or a literal path) with `blobStore = LocalBlobStoreConfig { rootDir = [path|./uploads|] }` (`path` is re-exported by `Core`).
   - Replace `blobStoreDir = config.uploadDir` (or a Text variable) by binding `let uploadDir = config.uploadDir`, converting with `Path.fromText uploadDir` into `rootDir`, and setting `blobStore = LocalBlobStoreConfig { rootDir }`. Make sure the configured upload directory default is non-empty.

4. Preserve all existing stateStoreBackend, maxFileSizeBytes, pendingTtlSeconds, cleanupIntervalSeconds, allowedContentTypes, and storeOriginalFilename settings, as well as existing EventModel.withFileUpload and Application.withFileUpload registrations (`@()` partial type applications continue to work). If switching an environment to S3 only when explicitly requested by the user, use `S3Config` from `Service.FileUpload.BlobStore.S3`, mark secret credential fields with `Config.secret`, avoid calling `show` on `FileUploadConfig S3Config`, and note that existing local files are not migrated automatically.

5. Build the application and run its test suite (`neo build` and `neo test --ci`, or the project's Cabal build and Hurl/Hspec upload tests). Report every modified file, the test results, and any upload path or storage migration choice that requires human review.
```

</details>

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.19.6...neo-v0.20.0)

## 0.19.6 — 2026-11-27

### Fixed

- **CLI**: The NeoHaskell installer now downloads and retains the pinned compiler, build and test tools, Haskell Language Server, HLint, Fourmolu, and local documentation tools. Projects with the same toolchain pin reuse those files after Nix garbage collection. Run `neo update` to install the toolchain for an existing managed installation. Project-specific dependencies still have their own build inputs. Repeating `neo generate` also preserves the timestamps of unchanged build files. ([change](https://github.com/neohaskell/NeoHaskell/commit/723e1a6d0acde4e93b80327e97ff054ab80a4975))

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.19.3...neo-v0.19.6)

## 0.19.3 — 2026-11-26

### Added

- **Framework**: Two `AsyncTask` operations help you test cleanup code. `AsyncTask.injectRuntimeFailure` raises a failure with your message inside a running task. It returns after delivery, so a test can check cleanup after an outside failure. It does not wait for cleanup to finish.

`AsyncTask.threadsLeftRunningBy` runs a task and reports threads that started while it ran and are still running when checked. This is a momentary snapshot. It also includes threads started by unrelated concurrent work.

Both operations are meant for tests. Existing apps need no changes. ([change](https://github.com/neohaskell/NeoHaskell/commit/13c655f7ddf8e37b3b39f0f90e2fb347451d76fe))

### Fixed

- **Framework**: The PostgreSQL, Simple and in-memory event stores now agree on when a write
is refused. Before this fix, some writes slipped through and could damage an
entity's history:

- On PostgreSQL, a write that says "add after event 5" when the stream only
  has events up to 3 was saved at position 6. That left a gap in the stream
  that could never be filled.
- On PostgreSQL, a write that expects the entity to exist was saved even when
  the entity had no events yet, which created it by accident.
- On every store, a write that says "add after event -1" or another negative
  position was saved.

These writes now fail with `ConsistencyCheckFailed`, and nothing is saved.
A write that says "add after event N" now succeeds only when N is the last
event in the stream, on every store. Commands that use `acceptExisting` or
`acceptAfter` get the usual conflict handling instead of a silently wrong
history. On PostgreSQL, sending the exact same events again after a
successful write still succeeds without saving them twice.

You do not need to change your app. Streams that already have gaps are not
repaired. ([change](https://github.com/neohaskell/NeoHaskell/commit/e0359ed9dc36c3d9939ac4d4d9db6d3455956e73))
- **Framework**: `Subprocess.runWithTimeout` now drains stdout and stderr together, so a child that writes more than a pipe can hold does not stall until its timeout. The function still returns complete output, including output larger than one MiB; there is no new capture limit or API change.

Timeouts and cancellation now close captured pipes and stop and reap the direct child, including a child that ignores TERM on macOS or Linux. Cleanup allows a one-second TERM grace before forced termination. This does not terminate descendants or provide a sandbox. No application changes are required. Existing callers can verify the fix by capturing large output and by checking that timed-out or cancelled direct children no longer remain running. ([change](https://github.com/neohaskell/NeoHaskell/commit/13c655f7ddf8e37b3b39f0f90e2fb347451d76fe))

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.19.2...neo-v0.19.3)

## 0.19.2 — 2026-11-24

### Added

- **Framework**: To publish a mug shop order detail page without exposing an order list, add `only [Lookup]` inside the query declaration. Reading a visible row by UUID returns that row. Requesting the collection returns HTTP 404. Existing queries continue to publish both routes by default. ([change](https://github.com/neohaskell/NeoHaskell/commit/f60da612bdf33f52878425486196a21fa346fc14))

### Fixed

- **Framework**: When an OAuth2 provider rejects a token request, your app now receives the
error that describes the rejection. Before this fix, a rejection such as an
expired refresh token or a reused authorization code crashed the request with
an uncaught JSON exception, so your `onFailure` callback and your token refresh
error handling never ran.

The errors are the existing `OAuth2Error` values:

- `InvalidGrant`, `InvalidClient`, and `ScopeDenied` when the provider returns a
  standard OAuth2 error. The message is the provider's description. If the
  provider sends no description, the message is the OAuth2 error code.
- `TokenRequestFailed` when the provider returns another error status. The
  message names the HTTP status only.
- `MalformedResponse` when the provider reports success and the response is not
  a valid token response.
- `NetworkError` when the provider cannot be reached.

This applies to the authorization code exchange and to the token refresh. Error
messages never contain the provider's raw response, so tokens cannot leak into
your logs through them. A token response larger than 10 MB now returns
`NetworkError`.

Existing applications do not need code changes. To check your app, connect an
account, revoke the app's access at the provider, and trigger a token refresh.
Your app receives a `RefreshFailed` error and does not crash. Most providers
report a revoked refresh token as `InvalidGrant`.

Framework code that imports `Http.Client.Internal` can also call the new
`postFormRaw`. It sends the form request that `Http.postForm` sends and returns
the status code and the undecoded body of every response. ([change](https://github.com/neohaskell/NeoHaskell/commit/77a4775f4736c837192b9e503344abc74fbd7326))

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.19.1...neo-v0.19.2)

## 0.19.1 — 2026-11-23

### Fixed

- **CLI**: The Neo CLI now builds with the patched terminal cache library. Update Neo to get the fix. Existing projects need no changes. ([change](https://github.com/neohaskell/NeoHaskell/commit/358a7229a1d3af447cf3d86eb7a0425f0b0ea10a))

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.19.0...neo-v0.19.1)

## 0.19.0 — 2026-11-23

### Breaking changes

- **Framework**: Your application now declares its Event Model as a plain value. Update existing Event Model declarations, launchers, and tests that inspect the model. The launcher sets output buffering and reports invalid declarations before starting services. Your commands, queries, configuration, and stored events do not need to change. ([change](https://github.com/neohaskell/NeoHaskell/commit/002dab37dfc28184944949c1f58b5e21efb96fa2))

### Added

- **Framework**: Declare events, entities, commands and queries with typed options from Derive. The entity lists its events once. Commands can use the application's sole public transport, and a query can project several entities using ordinary functions for its row keys and updates. ([change](https://github.com/neohaskell/NeoHaskell/commit/002dab37dfc28184944949c1f58b5e21efb96fa2))

### Improved

- **CLI**: New projects give each Counter event its own type and keep decisions, state updates and projections in the files that own them. The starter reads its HTTP port from configuration. You can switch from memory to local JSON Lines storage by selecting a directory in App.hs. ([change](https://github.com/neohaskell/NeoHaskell/commit/002dab37dfc28184944949c1f58b5e21efb96fa2))

### Migration from 0.18.2

#### Framework

1. In your application module, change `Result Text EventModel.EventModel` to `EventModel`. Import `Core` for the type and configuration builders. For example, replace `EventModel.eventModel`, `EventModel.appName`, and `EventModel.features` with `eventModel`, `appName`, and `features`. Keep the existing builder body, app name, store factory, transports, Features, and permissions. Keep `Service.EventModel` imports in Feature modules and wherever you use validation or model inspection.

   The application declaration changes as follows. The omitted builder body stays unchanged.

   ```diff
   -appEventModel :: Result Text EventModel.EventModel
   -appEventModel = EventModel.eventModel do
   +appEventModel :: EventModel
   +appEventModel = eventModel do
   ```

2. In `launcher/Launcher.hs`, replace the old `Service.EventModel` import with the launcher import shown below. Remove the explicit stdout and stderr buffering calls and their unused `System.IO` import. Keep `import Core`, `import App (appEventModel)`, and `import Task qualified`.

   ```haskell
   import Service.EventModel.Launcher qualified as EventModel

   main :: IO ()
   main = appEventModel |> EventModel.run |> Task.runOrPanic
   ```

   The old `Service.EventModel.run :: Result Text EventModel.EventModel -> Task Text Unit` is removed. The replacement `Service.EventModel.Launcher.run :: EventModel -> Task Text Unit` validates the declaration before starting it.

   Upgrade the CLI and framework together. Neo adds `nhcore:launcher` to the generated executable dependencies. If you manage Cabal yourself, add `build-depends: nhcore:launcher` inside the executable stanza. Add the same dependency to any other component that imports `Service.EventModel.Launcher`. Keep the application's existing dependencies.

3. Validate declarations before inspecting them in tests or custom tooling. Replace `case appEventModel of` with `case EventModel.validate appEventModel of`, with `Service.EventModel qualified as EventModel` imported. Keep handling `Err problem` as a validation failure. The `Ok model` value now has type `EventModel.ValidatedEventModel`. Change explicit type annotations for already validated models to that type. Pass it to `EventModel.modelName`, `EventModel.modelFeatures`, `EventModel.toApplication`, and `Service.EventModel.RuleRunner.declaredRules`, `runRules`, or `specFor`. Keep validation tests asserting their existing expected errors.

4. Preserve your event store, database settings, storage directory, event tags, and JSON encoding. This launcher migration requires no stored-data rewrite and no switch to the new derived event declarations. Keep custom event encoders and decoders. If you also choose to adopt named event payloads, check historical event tags and field encoding separately. Test historical decoding and replay on a copy of existing data before changing those declarations. Report unknown compatibility instead of deleting or rewriting history.

### Verify

Run these commands in your upgraded application directory.

1. Run `neo build`. It must exit successfully with the new launcher import and dependency.
2. Run `neo test`. Existing tests must pass, including tests for invalid model declarations and any rule-runner tests.
3. Run `neo run`. Exercise an existing command and query. Confirm that the command succeeds and the query returns the expected state. Stop and restart the app with its existing persistent store, if it has one. Confirm that the query still returns the previously stored state.

If a command fails or historical decoding is unverified, retain the failing test or data and report the unresolved case. Include the file, diagnostic, command, and observed outcome.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.18.2 to 0.19.0.
Migrate this existing NeoHaskell application's Event Model declaration and launcher. Preserve its domain behavior, app name, configuration, event store factory and directory, transports, Features, permissions, and custom event encoders and decoders. Do not replace the application with the Counter starter.

1. In the application module, replace the declaration type Result Text EventModel.EventModel with EventModel from Core. Replace configuration calls such as EventModel.eventModel, EventModel.appName, and EventModel.features with eventModel, appName, and features imported from Core. Keep the existing builder body. Keep Service.EventModel imports in Feature modules and wherever validation or inspection needs them.

2. In launcher/Launcher.hs, replace import Service.EventModel qualified as EventModel with import Service.EventModel.Launcher qualified as EventModel. Keep import App (appEventModel), import Core, and import Task qualified. Replace main with:
main :: IO ()
main = appEventModel |> EventModel.run |> Task.runOrPanic
Remove explicit stdout and stderr buffering calls and the unused System.IO import. The removed Service.EventModel.run accepted Result Text EventModel.EventModel. Service.EventModel.Launcher.run accepts the plain EventModel and validates it before startup. Upgrade the CLI and framework together. Neo generates the executable dependency nhcore:launcher. For a manually maintained Cabal file, add build-depends: nhcore:launcher inside the executable stanza. Add it to any other component importing Service.EventModel.Launcher. Preserve existing dependencies.

3. In tests and custom tooling, replace case appEventModel of with case EventModel.validate appEventModel of, using import Service.EventModel qualified as EventModel. Preserve Err handling and expected error assertions. Ok model is now EventModel.ValidatedEventModel. Update annotations for validated values. Pass that value to EventModel.modelName, EventModel.modelFeatures, EventModel.toApplication, and Service.EventModel.RuleRunner.declaredRules, runRules, or specFor.

4. Do not delete or rewrite stored events or change their tags, JSON fields, database settings, or storage directory. This migration does not require adopting derived named event payloads. Preserve custom codecs. If payload derivation is also requested, inspect historical encoding and test decoding and replay on a copy before changing event declarations. Report uncertain compatibility and leave the data intact.

5. In the upgraded application directory, run neo build and neo test. Both must exit successfully, including existing validation and rule tests. Run neo run and exercise an existing command and query. Confirm the expected state. For an existing persistent store, restart and confirm the old state is still queryable. Keep failing tests. Report changed files, the commands and their exit statuses, runtime results, and every unresolved case with its file and diagnostic. Identify checks you could not run. Do not claim success for a skipped or failing check.
```

</details>

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.18.2...neo-v0.19.0)

## 0.18.2 — 2026-11-23

### Fixed

- **CLI**: The installer explains when an existing `neo` or `neoctl` command blocks installation and identifies its path without replacing it. Installation, update, rollback, and uninstall messages explain the outcome and the next safe action in plain language. Installation errors remain visible when terminal cleanup also fails, and repeated restoration warnings appear only once.

The download launcher distinguishes its report from the installer's report. It no longer suggests an automatic retry after the installer has started. Noninteractive piped installation no longer passes the remaining shell script to the installer as input. ([change](https://github.com/neohaskell/NeoHaskell/commit/f6650caf9a7addb9052b52444c39d1c36b711e13))

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.18.1...neo-v0.18.2)

## 0.18.1 — 2026-11-20

### Added

- **CLI**: Run `neo generate --ci` to regenerate your project's Cabal and Nix files from
`neo.json` without compiling. Existing build, run, and test commands still
regenerate these files automatically. Generated executables can read their
package version through Cabal's `Paths_` module. ([change](https://github.com/neohaskell/NeoHaskell/commit/3bca6057eaf9b0b9a4f66b5ecf9f1099d843363d))
- **CLI**: The monorepo provides a separate `neoctl` package generated with `neo new`.
It reports the platform version and provides help through a NeoHaskell event
model. Invalid arguments exit with a help recovery message. ([change](https://github.com/neohaskell/NeoHaskell/commit/3bca6057eaf9b0b9a4f66b5ecf9f1099d843363d))

### Improved

- **CLI**: New platform releases include the installer and prebuilt Neo and neoctl packages
for Linux x86-64, Linux ARM64 and Apple Silicon. After installing a release,
run `neo update` to update both commands together. ([change](https://github.com/neohaskell/NeoHaskell/commit/3bca6057eaf9b0b9a4f66b5ecf9f1099d843363d))

### Fixed

- **CLI**: On Linux OverlayFS, `neo uninstall` can now remove its PATH entry from a shell profile when Linux reports an empty list of extended attributes. Profiles with visible extended attributes still require manual attention. ([change](https://github.com/neohaskell/NeoHaskell/commit/3bca6057eaf9b0b9a4f66b5ecf9f1099d843363d))

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.18.0...neo-v0.18.1)

## 0.18.0 — 2026-11-16

### Breaking changes

- **Framework**: Web commands can read the socket client address and User-Agent through `RequestContext.origin`. `Text.fromBytesIfValid` decodes valid UTF-8 bytes without throwing. Apps that construct `WebTransport` or `RequestContext` records directly must add the new fields. The trusted proxy set stays empty by default. ([change](https://github.com/neohaskell/NeoHaskell/commit/196e4dfff0d7d5015dd4385e7f329c71d0524a49))

### Added

- **Framework**: Read one query row with `GET /queries/{query-name}/{id}` using the UUID chosen by the query's `queryId`. A successful read returns the row as JSON. Missing rows and rows hidden by `canView` return the same HTTP 404 response. Query access checks still run before storage access. Existing query declarations need no changes, and collection endpoints remain available. ([change](https://github.com/neohaskell/NeoHaskell/commit/adf0b6c1332c9683c6c5e52fa865e299e088c95d))

### Migration from 0.17.1

#### Framework

Calls to `WebTransport.server` need no change. `emptyContext`, `anonymousContext`, `authenticatedContext`, and `trustedContext` already set `origin = Nothing`. If your app constructs either record directly, add the corresponding field below. Import `Service.Transport.Web` as `WebTransport` and `Service.Auth` as `Auth` to match the examples. Import `Set qualified as Set` if your app does not already import `Set`.

```diff
  , WebTransport.readinessProbe = Nothing
+ , WebTransport.trustedProxyAddresses = Set.empty
```

```diff
  , Auth.trustedBypass = False
+ , Auth.origin = Nothing
```

`WebTransport.server` leaves the trusted proxy set empty. Trust a proxy only when your deployment requires it. `trustedProxyAddressFromText :: Text -> Result Text TrustedProxyAddress` accepts an exact IPv4 or IPv6 literal. Handle `Result.Err` before adding a parsed address to the set. Treat request-origin values as untrusted. Do not store them in events or logs without a reviewed privacy and retention purpose.

### Verify

From the generated app's root, run:

```sh
neo build --ci
neo test --ci
```

Both commands must succeed. `neo test --ci` runs the app's Cabal tests and discovered Hurl scenarios.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.17.1 to 0.18.0.
Update this NeoHaskell app for the request-origin changes in NeoHaskell 0.18.0.

Find every app-authored full WebTransport and RequestContext record constructor. Leave WebTransport.server and the emptyContext, anonymousContext, authenticatedContext, and trustedContext helpers unchanged. Add trustedProxyAddresses = Set.empty to each direct WebTransport record. Add origin = Nothing to each internal RequestContext record.

For example, a WebTransport record that ends with readinessProbe = Nothing gains trustedProxyAddresses = Set.empty. An internal RequestContext that ends with trustedBypass = False gains origin = Nothing. Use the field qualification that matches the app's imports.

Import Set qualified as Set if the app does not already import Set.

Do not enable forwarded addresses by default. Verify that trustedProxyAddressFromText :: Text -> Result Text TrustedProxyAddress accepts exact IPv4 or IPv6 literals. If the app's deployment explicitly requires a trusted proxy, handle Result.Err. Add only a parsed Result.Ok address to the trusted set. Ask the app owner to settle an unclear proxy policy. Treat request-origin values as untrusted. Do not store them in events or logs without a reviewed purpose.

From the app root, run neo build --ci and neo test --ci. Both commands must pass. The test command runs the app's Cabal tests and discovered Hurl scenarios. Report changed files, command results, remaining direct record constructors, and any proxy policy that needs app-owner input.
```

</details>

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.17.1...neo-v0.18.0)

## 0.17.1 — 2026-11-06

### Added

- **Framework**: Integrations can save generated PDFs and other documents as owned files with `fileAccess.createFile`. Pass the owner captured by an authorized command, a stable document job key, and the document bytes. The returned `FileRef` works with the existing authenticated download route and has no temporary-upload expiry.

Retrying a completed job with the same owner, key, and metadata returns the same reference and preserves its first completed bytes. An unfinished job or a missing stored file requires the original bytes. Applications must explicitly reconcile abandoned jobs because file creation and the command that records its reference are separate operations.

Existing applications configured with `withFileUpload` keep their setup. To use the feature, create the file inside `Integration.action` and save its reference through a completion command. Verify that the owner can download the document and a retried job returns the same reference. ([change](https://github.com/neohaskell/NeoHaskell/commit/cc619bb61906fcb79f78b85a8e8b6dd9ec2beb69))

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.17.0...neo-v0.17.1)

## 0.17.0 — 2026-11-03

### Breaking changes

- **Framework**: You can now choose which network address and port your web server listens on. Add `EventModel.withHost "127.0.0.1"` and `EventModel.withPort 9090` in a named Event Model, or `Application.withHost "127.0.0.1"` and `Application.withPort 9090` in direct `Application` assembly. `WebTransport.host` also accepts `"*"`, the family preferences `"*4"` and `"*6"`, strict-family `"!4"` and `"!6"`, a bare address or hostname, or a bracketed IPv6 literal such as `"[::1]"`. Family preferences may fall back to the other family and do not guarantee strict isolation.

Loopback (`"127.0.0.1"` or `"::1"`) is the right choice when your reverse proxy runs on the same machine or in the same container as the app. If the proxy runs in its own container network or on another host, it cannot reach a loopback listener. Keep a non-loopback bind and restrict access with your firewall or network policy instead.

Invalid bind settings fail at startup with a clear message before opening sockets. An empty host, whitespace, a URL or path like `"http://127.0.0.1"`, a `host:port` pair, or malformed or non-IPv6 brackets (`"[]"`, `"[localhost]"`, `"[::1"`) fails with `Application.withHost: ...`. Port `0` and values outside `1..65535` fail with `Application.withPort: ...`. If the port is already in use or the address does not belong to this machine, startup stops with `WebTransport could not bind <host>:<port>: ...`.

The default remains port 8080 and Warp's existing `"*4"` IPv4 preference, including its fallback behavior. A custom transport host or port is preserved when the corresponding override is omitted.

This change is marked breaking for full-field record construction and prior ephemeral-port usage. `WebTransport` and `Application` each gained fields, so code that builds either record by naming every field must add the new ones. Apps using `WebTransport.server`, `EventModel.eventModel`, or `Application.new` need no change. A custom transport that previously used port `0` must choose a fixed port in `1..65535`. ([change](https://github.com/neohaskell/NeoHaskell/commit/efa79f0e1bc4fb4a9af4f1c706181c7a9c10d917))

### Fixed

- **Framework**: OpenAPI now describes query results as one page of rows and command responses with fields beside their `tag`. Regenerate API clients to replace types based on the old schema. HTTP response bodies did not change. ([change](https://github.com/neohaskell/NeoHaskell/commit/4cb078c88b8353c6fb723f051feb07bf06d4707e))
- **Framework**: The maintained testbed now runs its file upload, download, and upload error checks with the other HTTP tests. This catches file endpoint regressions in the project test run. Existing applications need no code or data change. ([change](https://github.com/neohaskell/NeoHaskell/commit/9a2afa0cc4e92cd697d913a410f970a63371ee8c))
- **Framework**: OpenAPI now describes an available protected value with its fields inside `contents`, matching the response returned by an authorized query. Generated clients can read a protected payload such as `firstSecret.contents.name` without a schema mismatch. Applications need no code change. ([change](https://github.com/neohaskell/NeoHaskell/commit/b9b3491476b87da7f3f60fe2ca9c5ad65febb0ba))

### Migration from 0.16.0

#### Framework

Search your code for a `WebTransport { ... }` or `Application { ... }` record written with every field. Also search for custom port `0` settings and change them to a fixed port in `1..65535`. Default-only apps need no migration.

- In a `WebTransport { ... }` record, add `host = "*4"` to keep the previous behavior, or `host = "127.0.0.1"` to accept local connections only.
- In an `Application { ... }` record, add `bindHost = Nothing` and `bindPort = Nothing`.

Prefer `EventModel.withHost` and `EventModel.withPort`, `Application.withHost` and `Application.withPort`, or `WebTransport.server { port = 9090 }` over naming every field.

### Verify

Build your app, start it, and request `/health` on the address you chose. To check the framework change itself, run `nix develop --command .agents/skills/tdd/scripts/test-match "WebTransport bind host and port" nhcore-test-service`. The suite checks `EventModel` and `Application` assembly, owned-instance identity with a competing-server negative control, loopback exclusion, early validation, bracketed IPv6 binding, and returned bind-failure cleanup.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.16.0 to 0.17.0.
My NeoHaskell app fails to compile after upgrading nhcore. `WebTransport` gained a `host :: Text` field and `Application` gained `bindHost :: Maybe Text` and `bindPort :: Maybe Int`. Find every place that builds a `WebTransport { ... }` or `Application { ... }` record by naming all fields (search for `WebTransport {`, `WebTransport$` followed by `{`, and `Application {`). In each `WebTransport` record add `host = "*4"` so it keeps listening on all IPv4 addresses as before. In each `Application` record add `bindHost = Nothing` and `bindPort = Nothing`. Preserve existing nonzero ports and other fields. If a custom transport uses port 0, explain that this feature rejects ephemeral ports and ask which fixed port in 1..65535 to use. Default-only `WebTransport.server`, `EventModel.eventModel`, and `Application.new` usage needs no edit. Then build the project and run its tests. Report which files you edited and whether the build and tests pass. If my app sits behind a reverse proxy that runs on the same machine or in the same container, tell me I can use `EventModel.withHost "127.0.0.1"` or `Application.withHost "127.0.0.1"` for local-only access. If the proxy runs elsewhere, tell me to keep the default bind. Do not change the bind host without asking.
```

</details>

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.16.0...neo-v0.17.0)

## 0.16.0 — 2026-11-02

### Breaking changes

- **Framework**: An Event Model now rejects an inbound Slice that omits or repeats a command and target entity pair promised by its typed worker. Validation reports assembled Slice errors with their Feature, Chapter, and Slice paths before application workers start. Applications with incomplete inbound declarations must list every typed worker output once. ([change](https://github.com/neohaskell/NeoHaskell/commit/eda8a1fa934478383bcc0cd26f43004781d100e2))

### Added

- **Framework**: An application can now start from one named Event Model. Its Features register the declared commands, queries, outbound handlers, and typed inbound workers, while the same model supplies configuration and transport. Existing applications that assemble `Application` directly can keep doing so. For a model-backed application, `EventModel.run appEventModel` replaces a second authored registration list, and each query receives events only from its declared sources and payloads. ([change](https://github.com/neohaskell/NeoHaskell/commit/ee513c56f6118cc9c35dd24e6679dcec2d89c8f2))
- **Framework**: An Event Model can now run its direct rules as generated Hspec examples. Each example checks a command's complete ordered events or rejection. Query examples check the action and all rows before and after the event. Register generators for requested values and call `specFor` in the test suite. Each sample has separate in-memory storage. Commands that accept an existing entity without emitting events now succeed without appending an empty payload. ([change](https://github.com/neohaskell/NeoHaskell/commit/ea75873fbd0da7da39124c82f328c2e70bdca629))

### Improved

- **CLI**: New applications now start with a Counter Feature and one named Event Model. The example declares its commands and query beside the Counter code, and the application starts from that model. The Counter HTTP workflow remains the same. Existing generated applications need no migration. ([change](https://github.com/neohaskell/NeoHaskell/commit/55a1ce5c8a79c548696ddb8b53b7625393d68fe5))

### Fixed

- **Framework**: Displaying an integration command payload now hides its data. This prevents a protected value's encrypted envelope and reference from appearing when an app logs the payload. Apps do not need to change their commands. ([change](https://github.com/neohaskell/NeoHaskell/commit/53452b9c2055bad027469f3c0eb816473e2a8def))

### Migration from 0.15.0

#### Framework

For each `inboundIntegration @Handler` Slice, compare its `triggersCommand` and `onTargetEntity` declarations with the handler's `InboundOutputsOf` pairs. Add missing pairs and remove repeated pairs. If the application starts with `EventModel.run`, the Slice registers the handler. Remove any separate `Application.withInboundHandler @Handler` registration for that handler in the model-backed application. If the application assembles and runs `Application` directly, keep its `Application.withInboundHandler @Handler` registration.

### Verify

Compile the application and run its inbound integration tests. For an application that starts with `EventModel.run`, evaluate its named `eventModel` before starting workers. In this repository, run `nix develop --command python3 core/test/Service/EventModel/check_compiler_rejections.py`, `nix develop --command cabal test --project-file=cabal.project.dev nhtestbed-spec-demo --test-show-details=direct`, and `nix develop --command .agents/skills/neohaskell-test/scripts/run-testbed --strict` against an isolated PostgreSQL database.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.15.0 to 0.16.0.
Find each inboundIntegration @Handler Slice and the executable that starts my NeoHaskell application. Compare its triggersCommand and onTargetEntity pairs with the handler's InboundOutputsOf type. Add every missing pair and remove any repeated pair. If the executable calls EventModel.run, use the Slice as the handler registration and remove any separate Application.withInboundHandler @Handler registration for that handler in the model-backed application. If the executable assembles and runs Application directly, keep Application.withInboundHandler @Handler. Compile the application, evaluate its named eventModel if it uses one, run its inbound integration tests, and report changed files and results.
```

</details>

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.15.0...neo-v0.16.0)

## 0.15.0 — 2026-10-30

### Breaking changes

- **Framework**: Event Model Slices now require implemented components. A declared command, query, entity, or event payload without its required implementation fails compilation. Applications cannot describe future components with `plannedEntity`, `plannedCommand`, `plannedProduces`, `plannedQuery`, `plannedReadsFrom`, or `plannedOnEvent`. ([change](https://github.com/neohaskell/NeoHaskell/commit/0ca306213afe31b5f23b3733de06fc8c1b76f541))

### Added

- **Framework**: An application can now describe its event flow in source-local Features. Export a Feature action beside its commands, queries, and integrations, then compose those actions in a named Event Model. The compiler checks typed event sources and command targets, and model evaluation checks each Slice has one primary shape. The description does not start workers yet. Existing application registration remains in place. ([change](https://github.com/neohaskell/NeoHaskell/commit/522a94bc2fe8e3187eb03a940231561656d56521))
- **Framework**: An Event Model state-change or state-view Slice can now keep direct Given-When-Therefore rules beside its implemented command or query. Rules hold concrete historical events, a typed command or incoming event, and an exact command or query outcome. A rule can request typed values and reuse them in the same block. The runner that generates and executes cases will follow separately; applications should keep their existing behavior tests. ([change](https://github.com/neohaskell/NeoHaskell/commit/ce5df894f75a80532a89f029dd8f15f72d177909))

### Fixed

- **Framework**: An outbound integration now reports a failed result when its callback command is rejected, fails, is unauthorized, or has no handler. Callback failure text stays out of dispatcher errors and logs. An application still decides when and how to retry a pending request. ([change](https://github.com/neohaskell/NeoHaskell/commit/829928e19db7d5e00ee9d1e98818af420cc73d32))
- **Framework**: An outbound integration now reports failure if its command handler returns without sending a result. Your application can keep an erasure request pending and retry it explicitly instead of treating the missing result as completion. No application code change is required. ([change](https://github.com/neohaskell/NeoHaskell/commit/23231da55d8e95bbe9e3084b2f4f768ebc80149c))

### Migration from 0.14.0

#### Framework

If your application used a `planned*` builder, implement that component before adding it to a Feature. Replace `plannedEntity` with `entity`, `plannedCommand` with `command`, `plannedProduces` with `produces`, `plannedQuery` with `query`, `plannedReadsFrom` with `readsFrom`, and `plannedOnEvent` with `onEvent`. Define the matching `Entity`, `Command`, `Query`, `QueryOf`, and event payload relationships. Generate each entity Event ADT with a separate `deriveEntityEvents` call. Keep the existing `Application` registrations until Event Model runtime wiring is available.

### Verify

Compile the application and run the command, query, and integration tests for every declared Slice. In this repository, run `nix develop --command python3 core/test/Service/EventModel/check_compiler_rejections.py` and `nix develop --command .agents/skills/neohaskell-test/scripts/run-testbed --strict`.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.14.0 to 0.15.0.
Find every plannedEntity, plannedCommand, plannedProduces, plannedQuery, plannedReadsFrom, plannedOnEvent, and sliceIsPlanned use in my NeoHaskell application. Implement the declared entity, command, query, and payload behavior before replacing each planned builder with entity, command, produces, query, readsFrom, or onEvent. Generate event ADTs separately with deriveEntityEvents, and preserve the existing Application registrations until Event Model runtime wiring is available. Remove any topology-only Slice whose behavior is not being implemented. Compile the app, run its command, query, and integration tests, and report the changed files, results, and any missing implementation that still blocks compilation.
```

</details>

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.14.0...neo-v0.15.0)

## 0.14.0 — 2026-10-30

### Breaking changes

- **Framework**: An application can now request deletion of one protected value through `Integration.Erasable.Erase`. The application checks who owns the record, records a pending request, and records completion or failure when the outbound action returns. Repeating a deletion reports `AlreadyErased`, so an application can finish a request after a restart without restoring the key. The remaining protected values stay available. ([change](https://github.com/neohaskell/NeoHaskell/commit/e3142bb358ab331e0a0efb539bf1fb8feeca1dbb))

### Added

- **Framework**: Apps can create protected values in commands with `Erasable.new` and carry them through events and queries. The PostgreSQL event store encrypts these values before storing events and keeps their keys separately. Apps can request deletion through `Integration.Erasable.Erase`, with authorization and retry tracking in application code. Follow the protected-value erasure migration when updating custom event stores or configuring PostgreSQL application scopes. ([change](https://github.com/neohaskell/NeoHaskell/commit/c2dc34b2590cffd8a5bc291d614b0491ba5ceb29))
- **Framework**: An inbound worker can now emit several command types, including commands for different entities. List each command and its target in a typed worker, then register the handler with `Application.withInboundHandler`. The compiler rejects undeclared commands and wrong targets. Startup reports a missing receiving service before the worker runs. Existing `Integration.inbound`, `Timer.every`, and `Application.withInbound` calls keep working. ([change](https://github.com/neohaskell/NeoHaskell/commit/9df0280ccd34a21c278892183e388e763d165eaa))

### Fixed

- **Framework**: Records with `DateTime` or `Maybe DateTime` fields can now derive `ToSchema`. Timestamp fields appear as strings in OpenAPI and JSON Schema, matching their JSON encoding. Applications that defined an orphan `ToSchema DateTime` instance as a workaround must remove that instance to avoid a duplicate-instance error after updating NeoHaskell. ([change](https://github.com/neohaskell/NeoHaskell/commit/6f534e067dc61140796e46d3c32e6c144b9f30d4))
- **Framework**: Web commands with acronym names now use the expected kebab-case URL. For example, `SaveIBAN` responds at `POST /commands/save-iban`, and OpenAPI lists the same path. Internal dispatch and MCP command names retain their original spelling.

If two different command names produce the same Web URL, service registration rejects the duplicate instead of choosing one command. Rename one of the commands before starting the service. ([change](https://github.com/neohaskell/NeoHaskell/commit/3c05e3d83cdb6d2579b653694918961154d59391))
- **Framework**: `actual |> shouldContain expected` now checks whether the actual array contains the expected subarray. `actual |> shouldNotContain expected` checks whether the actual array does not contain it. Both matchers previously checked the arrays in the opposite direction.

If you swapped the arguments to work around this bug, put the expected subarray first again. For example, change `expected |> shouldContain actual` to `actual |> shouldContain expected`. Run your tests to confirm that their assertions still check the intended array. ([change](https://github.com/neohaskell/NeoHaskell/commit/e07c3910cdf69baf16543bebf7b9338dc98b98e3))
- **Framework**: The maintained erasure example now checks that an erased value stays erased during concurrent owner requests, stale writes, and restart within one application instance. Its runner can use private loopback ports, and its crash check pauses only the selected local request. Application authors can run the example to check their erasure flow. The framework API and production erasure behavior are unchanged, so existing applications need no migration. ([change](https://github.com/neohaskell/NeoHaskell/commit/1abd28799061797b7dbf0d1e22ebcec7bbddd0bf))
- **Framework**: The maintained protected-erasure example now shows a case status that remains after erasure and is reconstructed from events after restart. Its automated checks assert the status alongside the erased value, explicit retry, and application completion. Application authors can use the example to test their own retention choices. The framework erasure API and behavior are unchanged, so existing applications need no migration. ([change](https://github.com/neohaskell/NeoHaskell/commit/34af414272051e3e19ac69dddf587308dbd90778))
- **Framework**: If a stored event is unreadable, query replay reports failure through `/ready` instead of marking an incomplete query ready. An affected HTTP query returns a generic 500 response while its projection reports rebuilding or failed. A query that reads a partial page during rebuilding also returns 500 if replay becomes ready before the response. Applications need no code change. The maintained testbed checks missing keys, malformed envelopes, and an unavailable key table without returning protected values. ([change](https://github.com/neohaskell/NeoHaskell/commit/b878164011e2177543c02b7d776a88d785134301))
- **Framework**: The PostgreSQL event store now rejects a retry that reuses a protected event's ID with a different payload, even when the retry omits the protected value. It also rejects the rest of that retry batch. Existing protected data and its erasure state stay intact. Applications need no code change for normal event writes. ([change](https://github.com/neohaskell/NeoHaskell/commit/708848a109251d6665ced9324e90c2c6dcf60e33))

### Migration from 0.13.0

#### Framework

Apps that build `PostgresEventStore` with a record constructor must add `erasableApplicationScope` with a stable, nonempty identifier for that application. For example, add `erasableApplicationScope = "my-application"` to the existing configuration record. Apps using `def` can set the field with a record update before creating protected values they intend to erase. The event store refuses outbound deletion when the scope is empty.

Apps that construct the exported `EventStore` record, including stores returned by a custom `EventStoreConfig` instance, must add all four fields introduced since 0.13.0. Existing `insert` implementations also need to reject protected values if the store cannot protect them. For a store without protected-value support, follow `Service.EventStore.Simple`, which also backs `Service.EventStore.InMemory`:

- `insertWithErasableKeys` takes new keys and an insertion payload. Reject a nonempty key array with `InsertionError (InsertionFailed "Erasable values require the PostgreSQL event store")`. With an empty key array, call the existing insertion implementation only after checking every event for protected values. Apply the same check to `insert` itself. Never store a plaintext fallback.
- `renderProtectedJson` takes a JSON value. Use the public JSON check below. Return ordinary JSON unchanged with `Task.yield`. Return `StorageFailure` whenever the check finds a protected marker, including a malformed envelope.
- `readErasableKey` takes a reference. Set `readErasableKey = \_ -> Task.throw (StorageFailure "Protected-value storage is unsupported by this event store")`.
- `eraseErasableKey` takes an `ErasureTarget`. Set `eraseErasableKey = \_ -> Task.throw (StorageFailure "Protected-value erasure is unsupported by this event store")`.

Inspect the JSON tree with the public `Json.parts` API. Reject any object with a `$erasable` key, regardless of its value or the other fields. Recurse through all object values and array elements. This also rejects malformed envelopes without decoding private framework types. For example, add this helper to the custom store's module:

```haskell
containsProtectedValue :: Json.Value -> Bool
containsProtectedValue value =
	case Json.parts value of
		Json.ObjectParts pairs ->
			pairs |> Array.any (\(key, nested) ->
				key == "$erasable" || containsProtectedValue nested)
		Json.ArrayParts values -> values |> Array.any containsProtectedValue
		Json.Scalar _ -> False
```

For `InsertionPayload Json.Value`, check every `insertion.event` with this helper. For a custom event type with a `Json.ToJSON` instance, check `Json.encode insertion.event` instead. Use the JSON representation that the store actually persists if it has a custom encoder. Keep the original payload for ordinary insertion. The helper takes JSON values, so adapt its call site to the store's event type and encoding.

Add `import Core` and qualified imports for `Array`, `Json`, and `Task` when using these helpers. Import `Error (StorageFailure, InsertionError)` from `Service.EventStore` and `InsertionFailure (InsertionFailed)` from `Service.Event`. Do not omit any field. Builds with `-Wall -Werror`, including this repository, reject incomplete record constructors. A store that supports protected values must implement all four operations. Its erasure operation has the one-reference `ErasureTarget -> Task Error ErasureResult` contract. Return `UnknownReference` only for a missing reference, `AlreadyErased` only for a known tombstone, and an error for scope denial or storage failure.

Existing protected keys written before this change remain readable but have no application scope. The new scoped deletion action will refuse those keys. A data owner must assess and migrate legacy keys under a separately reviewed process before using this action on them. Do not assign a scope to a shared key table without first proving which application owns each key.

The application must authorize requests and retain pending work. Register an outbound handler using `Integration.Erasable.Erase`, then record its result in an application command. The framework does not replay a lost result automatically. The maintained `OwnedProtectedEntity` testbed example shows explicit retry after a restart.

### Verify

Build each application and exercise all four new fields on every custom store. For an unsupported store, ordinary inserts and unprotected JSON must still work. Protected or malformed values, including markers nested in objects and arrays, must fail through both insertion paths and JSON rendering. For custom event types, exercise the actual event encoder before the check. Nonempty new-key arrays must fail even with an ordinary payload. Key reads and erasure must return `StorageFailure`. In this repository, run `nix develop --command cabal build lib:nhcore lib:nhtestbed` to check application wiring. With PostgreSQL running and ports 8080, 8081, and 8181 free, run `nix develop --command .agents/skills/neohaskell-test/scripts/run-testbed --strict`. The erasure scenario must show one `Erased` value, one `Available` value, a pending request after a rejected result, and a completed request after retry.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.13.0 to 0.14.0.
1. Find every application-owned PostgresEventStore record constructor and add a stable, nonempty erasableApplicationScope value unique to the application. For constructors based on def, set the field before using outbound erasure.

2. Find every custom EventStore record constructor, including those returned by EventStoreConfig instances. Add all four fields introduced since 0.13.0: insertWithErasableKeys, renderProtectedJson, readErasableKey, and eraseErasableKey.

3. For a store without protected-value support, follow Service.EventStore.Simple, which backs InMemory. Implement insertWithErasableKeys so a nonempty new-key array returns InsertionError (InsertionFailed "Erasable values require the PostgreSQL event store"). For an empty array, delegate to the existing insertion implementation only after rejecting protected values in every event. Add the same rejection to insert itself. Use only public APIs. Write a recursive containsProtectedValue :: Json.Value -> Bool helper with Json.parts. In Json.ObjectParts pairs, use Array.any to reject a pair when its key equals "$erasable" or its value recursively contains that key. In Json.ArrayParts values, use Array.any containsProtectedValue. In Json.Scalar _, return False. Reject every "$erasable" object, including malformed envelopes, without decoding private framework types. For InsertionPayload Json.Value, check each insertion.event. For custom event types with Json.ToJSON, check Json.encode insertion.event. If the store has a custom encoder, inspect the JSON representation it actually persists. Keep the original payload for ordinary insertion. Adapt the helper's call site to the store's event type and encoding. Implement renderProtectedJson to return ordinary JSON unchanged with Task.yield and to return StorageFailure for protected values or malformed protected envelopes. Set readErasableKey = \_ -> Task.throw (StorageFailure "Protected-value storage is unsupported by this event store") and eraseErasableKey = \_ -> Task.throw (StorageFailure "Protected-value erasure is unsupported by this event store"). Add import Core and qualified imports for Array, Json, and Task as needed. Import Error (StorageFailure, InsertionError) from Service.EventStore and InsertionFailure (InsertionFailed) from Service.Event. Never store a plaintext fallback or omit a field. Builds with -Wall -Werror reject incomplete record constructors.

4. Stores that support protected values must implement all four operations. A supporting store must delete only the named reference in its application, entity, and stream scope; distinguish a known tombstone from an unknown reference; and return an error for scope denial or storage failure. Preserve existing connection, OAuth, and file-upload settings. If the application needs erasure, put owner authorization and reference discovery in its commands and queries, use Integration.Erasable.Erase for one reference per request, and record completion or failure in its own entity. Keep pending requests until a result command commits and add an explicit retry path for a lost result. Do not assign a scope to legacy keys without proving their application ownership.

5. Build the application and exercise every custom store's four new fields. For unsupported stores, verify ordinary inserts and unchanged unprotected JSON, rejection of protected and malformed values nested in objects and arrays through both insertion paths and JSON rendering, rejection of nonempty key arrays, and StorageFailure from key reads and erasure. For custom event types, exercise the actual event encoder before the check. Run protected-value request, restart, retry, and authorization tests for applications that support erasure. Report every changed file, test result, and legacy-key ownership that remains unresolved.
```

</details>

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.13.0...neo-v0.14.0)

## 0.13.0 — 2026-10-28

### Breaking changes

- **Framework**: Outbound handlers can now receive one event payload. The runtime skips the handler
for other event types. Existing handlers that take the full event type need the
explicit `outboundIntegrationFullEvent` marker to keep their current behavior. ([change](https://github.com/neohaskell/NeoHaskell/commit/e411f0e0ea2ec504065267c987c98c3c0e5460aa))

### Added

- **Framework**: New applications can list an entity's event payload types in `deriveEntityEvents`.
The marker creates the parent event type and lets commands emit a single payload
type without writing its wrapper constructor. Existing event types and stored
events are unchanged. An application needs no migration to keep using a handwritten
event type. ([change](https://github.com/neohaskell/NeoHaskell/commit/b6bf53e813498ef4c2c53e5500c9c14f4dd3dbb2))

### Fixed

- **Framework**: JSON text decoding now preserves names and messages with accented characters, ñ, Japanese text, and emoji. Existing apps need no code changes. For example, decoding `"niño"` now returns `niño` instead of an error. ([change](https://github.com/neohaskell/NeoHaskell/commit/a8ca484045e9f263c4402746fe560bfdb73ce95b))

### Migration from 0.12.0

#### Framework

Find each `outboundIntegration ''Handler` or `deriveOutboundIntegration ''Handler`
whose `handleEvent` second argument is the entity's full event type. Replace
the marker with `outboundIntegrationFullEvent ''Handler` and import that name
from `Service.OutboundIntegration.TH`. The handler body and stored events stay
the same. To narrow the handler, give it one concrete payload argument, provide
an `EventVariantOf` mapping from the stored event type, and keep
`outboundIntegration ''Handler`.

### Verify

Run `neo build` and `neo test --ci` in the application. Exercise one matching
event and one unrelated event. A payload handler runs only for the matching
event. A full-event handler keeps its previous behavior.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.12.0 to 0.13.0.
Update my NeoHaskell outbound handlers for payload dispatch. Find each
`outboundIntegration ''Handler` or `deriveOutboundIntegration ''Handler` marker.
If `handleEvent` takes the entity's full event type as its second argument,
import `outboundIntegrationFullEvent` from `Service.OutboundIntegration.TH` and
use `outboundIntegrationFullEvent ''Handler` to preserve its behavior. Keep the
handler body and stored event type unchanged. For a handler that already takes
one concrete payload, keep `outboundIntegration ''Handler` and confirm that
`EventVariantOf` maps the stored event type to that payload. Run `neo build`
and `neo test --ci`. Report the changed files, test results, and any handler
whose payload mapping or intended event selection remains unclear.
```

</details>

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.12.0...neo-v0.13.0)

## 0.12.0 — 2026-10-26

### Breaking changes

- **Framework**: `AsyncTask.runWithCancellationEnabled` starts a child that can receive cancellation while its parent protects a handoff. It replaces `AsyncTask.runUnmasked`. Apps that call the old name need to update that call. ([change](https://github.com/neohaskell/NeoHaskell/commit/f70bf7f7b1854c0cc26b606d18a274182308225b))
- **Framework**: Framework code can compose `AtomicVar` reads and updates with conditional `ConcurrentMap` operations in one transaction. `Transaction` is now a distinct type, so application code that imports `AtomicVar.Transaction` or combines raw STM with `AtomicVar.peekSTM` must migrate. ([change](https://github.com/neohaskell/NeoHaskell/commit/9bc20f0b06821102dccb8e82c43860f0e7be48fd))
- **Framework**: Integration dispatch preserves atomic worker admission and drain during reaping and shutdown through a dedicated queue control. The constructor record change affects the framework builder and repository tests; application setup continues through `Application.withDispatcherConfig`. Event processing and `integration_result` logs keep their existing behavior. The temporary raw STM predicate operations `ConcurrentMap.getOrInsertIfM` and `ConcurrentMap.removeIfM` are removed in favor of typed transactions. ([change](https://github.com/neohaskell/NeoHaskell/commit/64c28a77047d47d151ffff30b3dd4925583de18d))

### Added

- **Framework**: `Http.Client` can now send PUT, HEAD, DELETE, POST and PATCH requests with a raw byte body and read the status code and headers of every response, including 4xx and 5xx. Use `Http.Client.sendSecure method request body` for HTTPS services and `Http.Client.Internal.sendRaw` for trusted loopback endpoints. `Http.getSecure` and `getRaw` keep working exactly as before.

HTTPS byte requests load the system certificate store while keeping certificate
and hostname checks and TLS 1.2 or later. Byte-level requests ignore environment
proxies and stop retaining response chunks as soon as the configured size limit
is exceeded, closing the response instead of waiting for the entire body.
The limit is not a fixed process-memory cap; network buffers can contain extra
bytes. The raw internal API remains caller-restricted, not a loopback validator.

Existing applications do not need code changes. To verify locally, run `./dev test "Http.Client" nhcore-test-core` and confirm the `sendRaw` and `sendSecure` examples pass. ([change](https://github.com/neohaskell/NeoHaskell/commit/c243b9787e361f54f6436dc07be06694c7198852))
- **Framework**: `Crypto` now offers the raw building blocks behind signatures: `Crypto.sha256` (32-byte digest), `Crypto.hmacSha256 key message` (raw HMAC that can be chained, any key length) and `Crypto.toHex` (lowercase hexadecimal). Use them when a protocol tells you exactly which bytes to hash or sign; keep using `Crypto.signWith` and `Crypto.verifyWith` for webhook secrets, which are unchanged.

Existing applications do not need code changes. To verify locally, run `./dev test "Crypto" nhcore-test-core` and confirm the `sha256`, `hmacSha256` and `toHex` examples pass. ([change](https://github.com/neohaskell/NeoHaskell/commit/c243b9787e361f54f6436dc07be06694c7198852))
- **Framework**: `Directory.withTemporaryFolder` gives a task a private, unique folder under the system temporary directory. It attempts to remove the folder when the task finishes, fails, or is cancelled. Use it for files that should last only as long as one operation. Existing apps need no changes. ([change](https://github.com/neohaskell/NeoHaskell/commit/f70bf7f7b1854c0cc26b606d18a274182308225b))
- **Framework**: `Task.withCancellationBlocked` lets a cleanup task finish an ownership handoff before cancellation can interrupt it, including while it waits. Use it only when the wait and cleanup can finish. A stalled task in this operation cannot be cancelled. `AsyncTask.isWaitingForExceptionDelivery` exposes a momentary status snapshot for cancellation tests. ([change](https://github.com/neohaskell/NeoHaskell/commit/f70bf7f7b1854c0cc26b606d18a274182308225b))
- **CLI**: New projects include shared instructions for Codex and Claude. The CLI keeps their framework guide matched to the exact NeoHaskell revision used by the project's build files, including a local framework source override. If the source resolves but the guide cannot be retrieved, the build continues and the instructions show that guidance is unavailable. Existing instructions and edited skills stay as the developer wrote them. ([change](https://github.com/neohaskell/NeoHaskell/commit/97d33f620444468070a0b470d52b128127c81187))
- **Framework**: Each framework revision includes an agent guide for core application patterns, reusable HTTP side effects, and external OAuth2 account connections. Developers and their agents can follow self-contained examples tied to the same revision as their app, without a framework checkout. ([change](https://github.com/neohaskell/NeoHaskell/commit/97d33f620444468070a0b470d52b128127c81187))
- **Framework**: Framework code can convert a `DateTime` to rounded Unix epoch milliseconds. Existing applications need no changes. ([change](https://github.com/neohaskell/NeoHaskell/commit/64c28a77047d47d151ffff30b3dd4925583de18d))

### Improved

- **Framework**: Command requests retain one safe result when decoding or handling fails, and cancellation still reaches blocked requests. Framework contributors can run the unconditional service-code lint check without an allowance for old findings. Public APIs and response formats are unchanged, so application projects need no migration. ([change](https://github.com/neohaskell/NeoHaskell/commit/f70bf7f7b1854c0cc26b606d18a274182308225b))

### Fixed

- **Framework**: A duplicate file upload no longer rewrites the existing stored blob when the blob store's existence check returns an error. The upload instead fails with "Failed to verify stored file content. Please retry." Backend details are logged at error level via `Log.critical`. A check that reports the blob present still reuses it; a check that reports it missing still restores the uploaded content. This does not change how the Local backend reports existence-check results.

A concurrent upload that loses a state-store conflict may already have written its own provisional blob. It attempts to delete that provisional blob; it does not rewrite the winner's existing blob when the winner's existence check returns an error. This check does not prevent another actor from removing a blob later.

No code or data changes are needed in applications. To verify locally, run `./.agents/skills/tdd/scripts/test-match "ContentDedup" nhcore-test-service` and confirm `dedup fails closed when the existence check errors` passes. ([change](https://github.com/neohaskell/NeoHaskell/commit/b71a18bb7a793189c4aeda5cab48f11b4b8baa29))
- **Framework**: The migration guidance for command event attribution now identifies the applications that need an edit. Applications using `Application.withService` and built-in transports need no source changes. Applications that construct a custom `ServiceRunner` for `Application.withServiceRunner` must update command handlers in the third result of `getEndpointsByTransport` to accept `Maybe EventMetadata` before the request context, request bytes, and response callback. The first two result maps are unchanged, and an empty third map needs no edit. This clarifies the already released 0.11.0 change for these supported application entrypoints.

For a handler that does not start another command, wrap its existing `EndpointHandler` as `\_sourceEvent requestContext body respond -> existingHandler requestContext body respond`. A handler that delegates to another dispatch handler must pass `sourceEvent` through. Keep the verified request context as the source of authorization. Stored event attribution does not grant permission to act as its user.

Code that imports the internal `Service.CommandExecutor.Core.execute` function directly must now group its event store, entity fetcher, and entity name into `ExecutionDependencies`. Pass `FromRequest requestContext` for a root command or `FromEvent requestContext sourceEventMetadata` for an event-triggered command. Handle the typed `CommandExecutionFailure` result instead of a `Text` error.

Build the application and run its command and integration tests. Execute a command and inspect its saved event. Check that `relatedUserSub` is the verified user and `correlationId` is the server request ID. For a command started by an event, check that `causationId` is the immediate source event ID. An absent source should not produce a `causationId`. ([change](https://github.com/neohaskell/NeoHaskell/commit/39d9e93f565aa4d7577e40497fde9b569256fec9))
- **Framework**: Secure URL validation checks both IPv4 and IPv6 DNS records under one timeout. When the timeout expires, it stops both lookups. Existing calls to `validateSecureUrlWithDns` keep the same type and validation errors. ([change](https://github.com/neohaskell/NeoHaskell/commit/64c28a77047d47d151ffff30b3dd4925583de18d))

### Migration from 0.11.0

#### Framework

Replace `AsyncTask.runUnmasked task` with `AsyncTask.runWithCancellationEnabled task`. The child still runs with cancellation enabled even when its parent starts it during a protected handoff. Keep ordinary `AsyncTask.run` calls when the child should inherit the parent's cancellation state.

### Verify

Search the app for `runUnmasked` and update each call. Run `neo build` and `neo test --ci` in the app. Both commands should finish successfully, and the search should find no old calls.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.11.0 to 0.12.0.
In this NeoHaskell app, replace every AsyncTask.runUnmasked call with AsyncTask.runWithCancellationEnabled. This is an API rename: the child still receives cancellation while its parent protects a handoff. Do not replace ordinary AsyncTask.run calls. Search for remaining runUnmasked uses, run neo build and neo test --ci, and report the changed files and command results. If a call relies on a different cancellation contract, report it instead of changing that call automatically.
```

</details>

#### Framework

Import `Transaction` from the `Transaction` module instead of `AtomicVar`. Use `ConcurrentMap.getOrInsertIfTransaction` and `ConcurrentMap.removeIfTransaction` for predicates that return `Transaction Bool`. Compose `AtomicVar.peekSTM` and `AtomicVar.modifyWithResultSTM` directly in those predicates. Use `Transaction.run` when a composed operation needs its own atomic commit. Raw `STM` operations cannot be mixed into a `Transaction`; keep those operations behind the owning framework concurrency module.

### Verify

Compile affected application code against the updated `nhcore` package. Run its tests for concurrent map replacement, conditional removal, and `AtomicVar` updates.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.11.0 to 0.12.0.
Find application imports of AtomicVar.Transaction and callbacks that combine AtomicVar.peekSTM or AtomicVar.modifyWithResultSTM with raw STM. Import Transaction from the Transaction module. Pass typed callbacks to ConcurrentMap.getOrInsertIfTransaction or ConcurrentMap.removeIfTransaction. Move unrelated raw STM callbacks into the concurrency module that owns their shared state. Replace standalone raw STM execution with Transaction.run only when the code is an owned Transaction. Preserve each callback's decision and all atomic updates. Compile the application against the updated nhcore package and run its concurrent map and AtomicVar behavior tests. Report changed files and results.
```

</details>

#### Framework

Replace `ConcurrentMap.getOrInsertIfM` with `ConcurrentMap.getOrInsertIfTransaction` and `ConcurrentMap.removeIfM` with `ConcurrentMap.removeIfTransaction`. Predicates that read or update an `AtomicVar` can compose `AtomicVar.peekSTM` and `AtomicVar.modifyWithResultSTM` in `Transaction`. Move predicates using other raw STM operations into the concurrency module that owns their shared state.

### Verify

Compile affected code against the updated `nhcore` package. Run tests that cover map replacement and conditional removal while worker status changes.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.11.0 to 0.12.0.
Find getOrInsertIfM and removeIfM call sites. Replace them with getOrInsertIfTransaction and removeIfTransaction using callbacks that return Transaction Bool. Keep map lookup, queue status changes, and removal in one transaction. For callbacks that use unrelated raw STM operations, move the coordinated operation into its owning concurrency module. Compile against the updated nhcore package and run concurrent replacement and conditional removal tests. Report changed files and results.
```

</details>

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.11.0...neo-v0.12.0)

## 0.11.0 — 2026-10-23

### Breaking changes

- **CLI**: NeoHaskell no longer publishes the standalone `neo-install` bootstrap. The
public `bootstrap.sh` URL stops working, and future Neo releases no longer
include installer assets. Future Neo releases also stop producing native CLI
assets for Linux ARM and Intel macOS. Historical releases and their assets
remain unchanged. New Neo CLI assets remain available for Linux x86-64 and
Apple silicon macOS. ([change](https://github.com/neohaskell/NeoHaskell/commit/991f800e99c44a72ca265511b1df004e2d32c69c))
- **Framework**: Events created by a command now record the verified user and a correlation ID. When an integration runs another command, its events retain that attribution and identify the event that caused them. JSON logs carry the same IDs through commands and integrations. Scheduled commands have a correlation ID without an invented user. Existing events stay unchanged. ([change](https://github.com/neohaskell/NeoHaskell/commit/deacffb43babc44cc12855f0897d7259901b3c33))

### Added

- **Integrations**: You can now pull the audio out of an uploaded video with the new
`Integration.Video.ExtractAudio` integration. Give it the video's file
reference and it returns mono 16 kHz WAV bytes (`audio/wav`). Upload those
bytes as a new file, save the returned `FileRef`, and pass that reference to
`Integration.Audio.Transcribe` with `mimeType = "audio/wav"`. By default,
extraction allows 180 seconds and stops at 25 MB; both limits are in the
config. It needs `ffmpeg` on the machine that runs your app (for example
`brew install ffmpeg`). If `ffmpeg` is missing, the action fails with a
message that tells you to install it. If the video itself cannot be
converted, your `onError` command receives the reason.

The dispatcher's `eventProcessingTimeoutMs` must cover video retrieval and
extraction. Raise it above the extraction timeout and expected retrieval time.
For example, `Just 200000` may fit a 180-second extraction, but it is not a
guarantee for every upload. The 30-second default can stop a slow operation
before your `onSuccess` or `onError` command is sent.
To keep the audio in a command, store it as Base64 text
(`result.audio |> Bytes.toBase64 |> Text.fromBytes`). The new
`Bytes.fromBase64` turns it back into the exact audio bytes
(`audioBase64 |> Text.toBytes |> Bytes.fromBase64`) and returns an error
instead of different bytes if the text is not valid Base64.

Existing applications do not need any changes. From a NeoHaskell checkout,
run `./.agents/skills/tdd/scripts/test-match 'Integration.Video' nhintegrations-test`
and confirm the extraction examples pass. They use a stand-in for `ffmpeg`,
so you do not need it installed to run them. ([change](https://github.com/neohaskell/NeoHaskell/commit/7bd77c0fd88a4b56091fc015388df85837e97d96))

### Fixed

- **Framework**: Concurrent commands that update the same entity now use the entity revision they actually read. If another command writes first, the stale command retries with fresh state instead of appending an outdated event. New-entity commands also prevent duplicate stream creation, while unconditional appends keep their existing behavior.

Existing applications do not need code or data migrations. From a NeoHaskell checkout, run `./.agents/skills/tdd/scripts/test-match 'Retry Logic' nhcore-test-service` and confirm the command-handler retry examples pass. PostgreSQL must be available for the PostgreSQL backend examples. ([change](https://github.com/neohaskell/NeoHaskell/commit/cab923c0b098fdb82ece539380719c0757ec9057))
- **Framework**: OpenAPI now preserves enum values exactly as declared in your schema.
For example, a derived enum that sends `"Pending"` in JSON now advertises
`"Pending"` in `/openapi.json`. Generated clients can match these values
without a casing mismatch. Your application's JSON format stays the same.
Regenerate clients from the updated specification to get the corrected values. ([change](https://github.com/neohaskell/NeoHaskell/commit/991f800e99c44a72ca265511b1df004e2d32c69c))
- **CLI**: A newly generated project now uses framework APIs that match the framework
revision pinned by its starter. Generate a project with `neo --ci new my-app`,
then run `neo --ci build` and `neo --ci test` from its directory. Both commands
should pass. Existing applications do not need edits for this fix. ([change](https://github.com/neohaskell/NeoHaskell/commit/36cd89bf60c19cfa89f2a20eca4716572c1e16f2))
- **CLI**: The Neo CLI now uses an updated TLS library that rejects malformed TLS 1.3 handshake messages sent at the wrong encryption level. This hardens HTTPS connections. Existing commands and configuration need no changes. ([change](https://github.com/neohaskell/NeoHaskell/commit/71893b6609b3ad190a6971360d226b85368c6d1f))

### Migration from 0.10.1

#### CLI

Remove scripts that call
`https://raw.githubusercontent.com/neohaskell/NeoHaskell/main/installer/scripts/bootstrap.sh`.
Existing copies of the old installer have no guarantee of working with future
Neo releases.

Download `neo-<target>` and `SHA256SUMS` from the same `neo-vX.Y.Z` release. The
new native targets are `x86_64-unknown-linux-gnu` and `aarch64-apple-darwin`.
New assets are no longer produced for `aarch64-unknown-linux-gnu` or
`x86_64-apple-darwin`; historical release assets remain unchanged. No
replacement installation method is defined here for those platforms. Compare
the downloaded asset's SHA-256 with its line in `SHA256SUMS`. From a NeoHaskell
checkout, the verified release helper checks the selected asset and installs
it atomically:

```sh
mkdir -p "$HOME/.local/bin"
./.agents/skills/neohaskell-release/scripts/neo-release install \
  "$HOME/Downloads/neo-vX.Y.Z" x86_64-unknown-linux-gnu \
  "$HOME/.local/bin/neo"
"$HOME/.local/bin/neo" --version
```

Use `aarch64-apple-darwin` on an Apple silicon Mac. The example invokes the
installed destination directly. Add `$HOME/.local/bin` to `PATH` to run `neo`
by name. Confirm the binary reports the version you downloaded. Nix setup for
building and running generated projects remains a separate prerequisite; use
the existing [Nix installation instructions](https://nixos.org/download).

### Verify

Confirm that the release directory contains the selected `neo-<target>` asset
and `SHA256SUMS`. Install it with the verified helper, then run the installed
destination's `--version` command and confirm it prints the selected release
version. Keep project build and run verification unchanged after installation.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate CLI from NeoHaskell 0.10.1 to 0.11.0.
Migrate uses of the retired NeoHaskell installer to direct Neo CLI release
assets. The public bootstrap path
https://raw.githubusercontent.com/neohaskell/NeoHaskell/main/installer/scripts/bootstrap.sh
and the standalone installer release assets are retired. New Neo CLI assets are
no longer produced for `aarch64-unknown-linux-gnu` or `x86_64-apple-darwin`.
Historical release assets remain unchanged. Existing installer binaries have
no guarantee of working with future Neo releases.

Find scripts and setup instructions that call the bootstrap URL. Replace that
step with a download of `neo-<target>` and `SHA256SUMS` from the same
`neo-vX.Y.Z` release. The supported targets are `x86_64-unknown-linux-gnu`
and `aarch64-apple-darwin`. Verify the selected asset against the manifest
with the platform checksum tool before placing it on PATH. The verified
repository helper is `.agents/skills/neohaskell-release/scripts/neo-release`;
its `install <dir> <target> <dest>` command verifies the bytes during atomic
installation. Preserve the existing external Nix setup for generated projects.

Use the following standalone example from a shell with `curl`, `awk`, and
either `sha256sum` or `shasum` installed. It downloads both files from the
same release, checks the selected asset, installs it, and prints its version.

~~~sh
set -eu
version=0.11.0
target=x86_64-unknown-linux-gnu
download_dir="$HOME/Downloads/neo-$version"
destination="$HOME/.local/bin/neo"
release_url="https://github.com/neohaskell/NeoHaskell/releases/download/neo-v$version"
mkdir -p "$download_dir" "$HOME/.local/bin"
curl -fL "$release_url/neo-$target" -o "$download_dir/neo-$target"
curl -fL "$release_url/SHA256SUMS" -o "$download_dir/SHA256SUMS"
expected=$(awk -v name="neo-$target" '$2 == name {print $1}' "$download_dir/SHA256SUMS")
test -n "$expected"
if command -v sha256sum >/dev/null 2>&1; then
  actual=$(sha256sum "$download_dir/neo-$target" | awk '{print $1}')
else
  actual=$(shasum -a 256 "$download_dir/neo-$target" | awk '{print $1}')
fi
test "$actual" = "$expected"
install -m 0755 "$download_dir/neo-$target" "$destination"
export PATH="$HOME/.local/bin:$PATH"
"$destination" --version
~~~

Use `aarch64-apple-darwin` for an Apple silicon Mac. Add `$HOME/.local/bin`
to your shell configuration to keep `neo` on `PATH` in new sessions. If a
consumer uses a retired native target, flag the need for an owner-selected
installation method instead of proposing an unverified replacement.

Run the installed destination's `--version` command and check that it reports
the chosen release. Preserve unrelated setup behavior. Report changed files,
commands and results, and any script whose owner must choose a different
installation method. Do not restore the bootstrap, publish assets, or assume
old installer binaries are compatible with future releases.
```

</details>

#### Framework

Applications built with `Application` and the built-in transports need no code changes. If your code calls `CommandExecutor.execute` directly, pass `Nothing` before the request context for a root command. Pass `Just sourceEvent.metadata` for a command triggered by an event.

If your code calls `ServiceRunner.getEndpointsByTransport` directly, its third result now contains `DispatchHandler` values. Each handler takes `Maybe EventMetadata` before the existing request context, command bytes, and response callback. Update any explicit map type and pass `Nothing` for autonomous work or `Just sourceEvent.metadata` for an event callback. Stored user attribution does not grant authorization.

### Verify

Build the application and run its command and integration tests. Execute a command and read its saved event. Check that `relatedUserSub` is the verified user and `correlationId` is the server request ID. For an event callback, check that `causationId` is the immediate source event ID.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.10.1 to 0.11.0.
Update this NeoHaskell application for event attribution. Find direct calls to CommandExecutor.execute. Add Nothing before the request context for root commands, or Just sourceEvent.metadata for commands triggered by an event. Find direct calls to ServiceRunner.getEndpointsByTransport. Change explicit types for its third result from Map Text EndpointHandler to Map Text DispatchHandler. Pass Nothing or Just sourceEvent.metadata to each dispatch handler before its existing arguments. Keep verified request claims and stored event attribution separate. Do not change application authorization rules. Build the application, run its command and integration tests, execute a command, and read its saved events. Report the changed files, test results, and any calls whose event source is unclear.
```

</details>

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.10.1...neo-v0.11.0)

## 0.10.1 — 2026-09-22

### Added

- **Framework**: Declare events, commands, entities, queries, and outbound integrations with
`deriveEvent`, `deriveCommand`, `deriveEntity`, `deriveQuery`, and
`deriveOutboundIntegration`, all available through `import Core`.

The new `deriveEntity ''CartEntity ''CartEvent` helper generates routine entity
instances and connects your `initialState`, `update`, and `getEventEntityId`
functions. Existing custom instances remain supported. The previous marker
names still work, so existing applications need no changes. ([change](https://github.com/neohaskell/NeoHaskell/commit/4ba756552d2b5ba20c734ba9ae29fa31dab3a11e))

### Fixed

- **CLI**: Applications can use the framework's declaration helpers without adding language
pragmas to their source files. Neo now enables the required deriving strategy in
the project settings it generates for application, library, and test components.

After updating Neo, run `neo build` and `neo test` from your application directory.
Neo refreshes the generated settings; no manual Cabal configuration is needed. ([change](https://github.com/neohaskell/NeoHaskell/commit/4ba756552d2b5ba20c734ba9ae29fa31dab3a11e))

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/neo-v0.10.0...neo-v0.10.1)

## 0.10.0 — 2026-09-15

### Breaking changes

- **CLI**: The Rust Neo CLI joins NeoHaskell, its integrations and starter under one
platform version. It creates a complete starter project, builds and tests it,
and includes the browser IDE. Projects made with the old 0.9 Haskell CLI need
a configuration and launcher update; `neo shell` is replaced by `nix develop`.
The Rust CLI and IDE already shipped separately as `neo-v0.1.x`: users with
that project layout can keep it while applying any framework API migrations. ([change](https://github.com/neohaskell/NeoHaskell/commit/1fcad50a1e945c24cfc20008219642bfeae8e173))
- **Framework**: Apps upgrading from 0.9.0 need to update event-store calls and several core
helpers. Text and array appends now take the value being extended last;
mutable variables run inside `Task`; durable-channel writes accept batches;
and JSON constraint names and subprocess error types have changed. The guide
below preserves existing ordering, error handling and event identities. ([change](https://github.com/neohaskell/NeoHaskell/commit/1fcad50a1e945c24cfc20008219642bfeae8e173))

### Added

- **Framework**: Build an app around its recorded history: define commands such as “add an item,”
  events such as “item added,” and queries that build the lists users see. The new
  service framework connects these parts, checks their types, and supplies the
  following capabilities. Existing 0.9 apps can adopt them after applying the
  core/event-store migration guide.

  - **Commands and saved state.** Declare entities, events, commands and queries
    with the framework's derivation helpers instead of writing their supporting
    instances by hand. Command execution checks access, rejects invalid decisions
    and retries conflicting updates. Entity fetching rebuilds state from events;
    optional snapshots avoid replaying the same old history on every fetch.
    `Uuid.generateV5` and `Decider.generateDeterministicUuid` let an app derive a
    repeatable ID from a namespace and a natural key, such as an external order ID.
    Verify accepted, rejected and repeated commands with the app's domain tests.

  - **Storage that survives restarts.** Use the PostgreSQL event store for shared
    database storage, or SimpleEventStore's optional JSONL files for local
    persistence. PostgreSQL subscriptions catch up after a listener reconnect;
    fixes prevent missing events during that catch-up and release subscription
    connections on unsubscribe. PostgreSQL settings include explicit pool sizes
    and TLS modes. Configure storage and restart a test instance to check that its
    history recovers and PostgreSQL subscriptions resume. Database event listeners
    require a direct,
    session-preserving connection.

  - **Lists, filters and pages.** Queries maintain read models: saved views of
    events used to answer requests. They can use memory or PostgreSQL storage.
    HTTP responses include `items`, `total`, `hasMore` and `effectiveLimit`, so a
    screen can request one page at a time. The default page contains at most 100
    items, with a maximum of 1,000 per request. Results and counts respect query
    authorization. NeoQL supplies field access and equality filtering. Test
    first/next/empty pages and access restrictions in your app before connecting
    the UI.

  - **Sign-in and access rules.** JWT authentication validates signed access
    tokens; OAuth2 support connects external accounts, stores tokens and refreshes
    them. Typed configuration loads fields from flags, environment variables and
    `.env` files, reports missing or invalid values, and supports secret fields.
    Commands can declare public or authenticated access. Multi-tenant commands
    and the `tenantOnly` query filter let apps separate each customer's data when
    explicitly configured. Test both allowed and denied requests, including users
    from different tenants; adding sign-in alone does not select your access rules.

  - **HTTP, command-line and agent access.** Expose service commands and queries
    through HTTP, an app-specific CLI, or MCP (the protocol coding assistants use
    to call tools). Internal commands can serve integrations without becoming
    public endpoints. Generated JSON schemas and OpenAPI descriptions reflect
    command inputs and paginated query responses. WebTransport supports CORS for
    browser clients. Select the transports your app needs and exercise their
    requests, including invalid inputs and denied access.

  - **Uploads and downloads.** Apps can validate uploaded file sizes and types,
    retain an opaque file reference, confirm or delete files, and control download
    access. Local blob storage keeps bytes; the optional PostgreSQL file-state
    store keeps lifecycle information. Deduplication reuses identical content for
    the same owner and restores a missing blob on re-upload. Configure both stores
    for your deployment, then test upload, authorized download, rejection and
    deletion with real files.

  - **Startup and diagnostics.** HTTP can start accepting health checks while
    queries rebuild from history. With readiness enabled, `/ready` stays at 503
    until the read models are usable; route traffic after it reaches 200.
    PostgreSQL query checkpoints support resuming rebuilds. Structured logging
    adds command and event context, and line-buffered output reaches container
    logs promptly. Follow the [deployment guide](https://github.com/neohaskell/NeoHaskell/blob/d2201cc555d55cc558d751ff67d04569a42eda18/website/src/content/docs/guides/deployment.mdx)
    for separate startup, liveness and readiness probes; test a cold restart,
    rather than only an already-warm process.

  - **Everyday data and concurrency helpers.** Fixed-point `Decimal` provides
    money-oriented arithmetic and formatting; `Crypto` signs and verifies
    HMAC-SHA256 messages with an opaque key type. Arrays gain trimming, searching,
    chunking and zipping helpers; Bytes gains binary conversions, slicing and
    Base64 support. Map and Maybe gain convenience operations, and `Text.escapeHtml`
    escapes text for HTML. Concurrent maps, streams and atomic variables support
    shared work; asynchronous tasks gain cancellation and racing. `Parser` and
    `Layout` help parse and format text, with comment/function syntax primitives.
    These primitives do not constitute a complete new language compiler. Adopt
    the helpers where needed and retain boundary tests for your data formats,
    rounding, authentication and cancellation behavior. ([change](https://github.com/neohaskell/NeoHaskell/commit/1fcad50a1e945c24cfc20008219642bfeae8e173))
- **IDE**: View and edit your app's event model in the browser with `neo ide`. The IDE is
  bundled into the Neo CLI, opens locally at `127.0.0.1:2323` by default, and
  saves the diagram in `event-model.json`. It can show commands, events, queries
  and their connections, validate references, and synchronize information from
  source files. This brings the IDE already available in the independent Neo
  CLI series into the coordinated NeoHaskell release.

  From the project root, run `neo ide` and open its printed URL. Review autosaved
  changes before committing the model. You can keep working in your usual source
  editor; adopting the diagram is optional.

  Use `neo validate` to check an existing model without opening the browser;
  expect exit code 0 for a valid file. `neo inspect domains` and
  `neo inspect wiring` show what Neo can discover from your source. When you
  intend to update the model from code, run `neo inspect sync` and review the
  resulting diff: that command writes to `event-model.json`. A missing or invalid
  model makes validation fail; it is not treated as a successful check. ([change](https://github.com/neohaskell/NeoHaskell/commit/1fcad50a1e945c24cfc20008219642bfeae8e173))
- **Integrations**: Connect app events to external services through the new `nhintegrations`
  package. Configure an integration's request and the commands to run on success
  or failure; the framework handles dispatch. These integrations are additions
  since 0.9.0, so there are no old integration imports to rename in a 0.9 app.

  - **HTTP and email:** call external HTTP endpoints with `Integration.Http`,
    send transactional email with `Integration.Brevo`, or use Azure Communication
    Services through `Integration.Acs`.
  - **AI conversations and tools:** use `Integration.OpenRouter` or
    `Integration.AzureAI` for chat completions. `Integration.Agent` lets a model
    call typed application commands as tools. Register only the commands and
    permissions you intend the agent to have.
  - **Documents and recordings:** `Integration.Pdf.ExtractText` extracts text
    from digital PDFs with `pdftotext`; `Integration.Ocr.Ai` extracts text from
    documents/images through a selected multimodal model. `Integration.Audio.Transcribe`
    supports WAV, MP3, M4A and OGG recordings. AI extraction/transcription sends
    content to the selected provider through OpenRouter. Configure the MIME type
    and model for the actual input; large-file chunking and streaming transcription
    are not supplied. For long transcription requests, make the integration
    dispatcher's timeout at least as long as the request timeout.
  - **Oura:** connect an Oura account with OAuth2 and access typed sleep, activity,
    readiness and other Oura API v2 data through `Integration.Oura`.

  Add `nhintegrations` to your app's dependencies, configure the chosen service's
  credentials and required local tools, and register its outbound handler. Use
  an isolated test account or a fake integration to check the success and failure
  commands before sending real emails or changing external data. Also test token
  refresh where applicable. Provider accounts and usage are separate from a
  Codex subscription. The release process itself requires no paid AI API. ([change](https://github.com/neohaskell/NeoHaskell/commit/1fcad50a1e945c24cfc20008219642bfeae8e173))

### Migration from 0.9.0

#### CLI

### Choose the path matching your project

If your app already has `neo.json` with `neo-version`, a `launcher/Launcher.hs`
and the Rust CLI layout, keep that layout. Updating the CLI does not
automatically change an existing app's framework pin. Compare its
`neo-version` with `neohaskell.source_revision` in this release's
`neo-compatibility.json`; updating that pin is a framework upgrade and needs
the relevant API migrations and tests.

For projects created with the **0.9 Haskell CLI**, use the following steps.
They preserve the app's behavior; a simple command-line program need not become
a web service.

### Prepare a reference project

Download the native binary for your OS/CPU from the
[0.10.0 release assets](https://github.com/neohaskell/NeoHaskell/releases/tag/neo-v0.10.0),
along with `SHA256SUMS` and `neo-compatibility.json`:

| Computer | Binary |
| --- | --- |
| Mac, Apple Silicon | `neo-aarch64-apple-darwin` |
| Mac, Intel | `neo-x86_64-apple-darwin` |
| Linux, ARM64 | `neo-aarch64-unknown-linux-gnu` |
| Linux, x86-64 | `neo-x86_64-unknown-linux-gnu` |

Run `shasum -a 256 <downloaded-file>` (or `sha256sum` on Linux) and compare its
hash with that file's entry in `SHA256SUMS`. Make the verified binary executable
with `chmod +x <downloaded-file>`, then install it as `neo` in a directory on
your PATH. Check `neo --version` reports 0.10.0 before migrating. With Nix and Git available, create a
reference in a separate temporary directory, using your app's existing package
name so generated names match:

```sh
neo --ci new my-app
```

Use `neo --ci new my-app --library` for a library; it has no executable launcher.
Replace `my-app` with your own package name. The starter is embedded in the
binary; resolving or building dependencies can still require network access.
Keep your original project and Git history, and bring over the needed scaffold
files on an upgrade branch rather than replacing the app with the example.

### Update configuration and build files

Keep `name`, `version`, `description`, `author` and `license`
from your existing `neo.json`; review each dependency as described below. The application's `version` remains its own
version. Add `neo-version` using the full 40-character revision generated by
the new CLI, and set `type` to `executable` or `library` as appropriate.

Dependency values now have meaning: the 0.9 generator used the package names
and ignored the values. For a Hackage dependency, use a `hackage:` key and a
supported npm-style version range, for example:

```json
"dependencies": {
  "hackage:aeson": ">=2.0.0 <3.0.0"
}
```

Choose the range your app needs; this example is not a required Aeson upgrade.
A bare key uses the NeoPackages registry. Git/local dependencies use values
such as `github:owner/repo#ref`, `git:https://host/repo.git#ref`, or
`file:../local-lib`. Preserve the selected source and intended versions; old
arbitrary values or Cabal-specific constraints are not automatically valid.

The old optional `overrideNeohaskell` setting is no longer read. Record why
it was used before removing it. For a normal upstream dependency, replace it
with the release's `neo-version`; if it pointed to a local checkout or custom
fork, resolve that build arrangement with the owner before running the
regeneration commands below. `neo-version` alone cannot represent a different
repository or local path; an unresolved override means migration is incomplete.

`neo build`, `neo test` and `neo run` regenerate `<name>.cabal`, `cabal.project`
and `flake.nix`. Put supported dependency settings in `neo.json`. Save any
custom flags, source directories, native dependencies or Nix overrides from
the old files and check whether the generated configuration represents them.
Unsupported custom build settings need a deliberate solution before migration
can be considered complete.

### Preserve the executable entrypoint and tests

The old scaffold called `<PascalName>.run :: Task Text ()` through
`.launcher/Main.hs`. The new executable entrypoint is
`launcher/Launcher.hs`, containing `module Main`; the generated Cabal file uses `launcher/` for the
executable and `src/` for library modules. The old `.launcher/` path is no longer
used. For a simple program, the new launcher can
continue to run the same task:

```haskell
module Main where

import Core
import MyApp qualified
import Task qualified

main :: IO ()
main = MyApp.run |> Task.runOrPanic
```

Replace `MyApp` with your existing module name. For an app adopting the service
framework, follow the new starter's `src/App.hs` / `app :: Application` and
`Application.run` setup instead. Preserve the app's actual startup behavior,
arguments and side effects. Do not copy the starter's service `src/App.hs` over
a simple app's existing source.

Keep application source in `src/`, merge existing tests into the new `tests/`
setup, and inspect `.envrc`, `.env.example`, Docker configuration and editor
settings before adopting them. Do not replace real configuration with starter
example values or commit secrets. The scaffold installs a Git lock hook;
`neo lock` helps protect existing event definitions from accidental edits.
Review `.locked-files` and the hook before recording intentional migrations.
Do not lock incompatible code and then skip the check just to make a build pass.

Replace scripts or editor tasks calling `neo shell` with `nix develop` in the
project directory. Optional `neo skills setup --dry-run --tool codex` previews
available agent guidance; installing skills is separate from migrating code.

### Verify

From the upgraded application root, run:

```sh
neo --ci build
neo --ci test
```

Expect a successful build and passing app tests. For an executable, also run
`neo --ci run` with development configuration and check its actual behavior:
for example, its expected terminal output or a real HTTP request. Stop the app
once the smoke check is complete. Libraries need their API tests, not `neo run`.

Confirm `neo.json`'s `neo-version`, the regenerated Nix source revision and
Cabal source tags agree with the intended release. Inspect the diff for lost
source, dependencies, test assertions and custom configuration. If the app has
an event model, `neo validate` should pass; do not treat a missing model as a
reason to create unrelated product features.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate CLI from NeoHaskell 0.9.0 to 0.10.0.
Upgrade this application's NeoHaskell tooling from the 0.9 Haskell CLI to the
0.10 Rust Neo CLI, preserving its behavior, Git history, sources, tests and
configuration. Work on a branch and inspect the current layout first.

If neo.json already has neo-version and the app already uses the Rust CLI
launcher/build layout (including users of neo-v0.1.x), keep that layout. A CLI
update does not change the existing framework pin. Compare it with the release's
neo-compatibility.json neohaskell.source_revision; apply framework migrations
and tests before intentionally changing it.

For an old 0.9 layout, create a reference project in a separate temporary
parent directory using `neo --ci new <existing-package-name>`; add --library
only for a library. Keep the original repository. Preserve neo.json name,
application version, description, author and license; add the
reference's immutable 40-character neo-version and the correct type. Review
all dependencies: 0.9 ignored their values. Current Hackage entries use
"hackage:name": "<npm-style-range>"; bare keys select NeoPackages. Git/local
values use git:<url>#ref, github:<owner>/<repo>#ref, or file:<path>. Convert old
values to preserve intended sources/versions, not just their spelling. The old
overrideNeohaskell field is no longer read: document any custom fork/local
checkout and get its build mapping resolved before removing it or running regeneration. Never substitute
main for the release's compatible revision.

Preserve src/ and tests. The executable now uses launcher/Launcher.hs with
module Main. It can retain the old module's `run :: Task Text ()` by calling
`MyApp.run |> Task.runOrPanic` (replace MyApp with the actual module). Do not
convert a simple program to a service unnecessarily. Apps adopting services can
follow the starter's App.app/Application.run pattern. Libraries have no launcher.
The CLI regenerates <name>.cabal, cabal.project and flake.nix; put supported
dependency configuration in neo.json and report any custom build settings that
cannot be represented. Review .envrc, environment examples, Docker/editor files,
.locked-files and Git hooks. Preserve actual environment values securely and
never commit secrets. Replace neo shell in scripts with nix develop.

Run neo --ci build and neo --ci test. For executables, run neo --ci run with
safe development configuration, verify the app's actual output or endpoint and
stop it afterward. For libraries, run API tests without neo run. Verify emitted
Nix/Cabal revisions agree with neo-version and the release compatibility file.
If event-model.json already exists, run neo validate. Report changed files,
commands/results, unresolved build overrides and behavior requiring the owner's
judgment. Do not delete tests, bypass lock checks to hide failures, deploy,
change production data or publish a release.
```

</details>

#### Framework

Apply only the sections matching APIs your app uses. Commit or back up the app
before starting, and test against a copy of any persistent data.

### Preserve the order of appended text and arrays

These calls still compile but produce the opposite order if left unchanged:

| 0.9 code | Replacement with the same result |
| --- | --- |
| `Text.append "butter" "fly"` | `"butter" \|> Text.append "fly"` |
| `Array.append left right` | `left \|> Array.append right` |

The first row must still produce `"butterfly"`. The second must put every
item from `left` before every item from `right`. For direct calls, reverse the
arguments instead: `Text.append suffix subject` or `Array.append right left`.
Generic `Collection.append` on arrays uses the same reversed argument order.
The `Appendable` `(++)` operator is unchanged. Review partial applications and
folds individually: a blanket swap can reverse
an entire accumulated list. Include empty inputs and distinct values in tests.

### Move mutable variables into Task

`Var.new`, `Var.get` and `Var.set` now return `Task error value`, replacing
`IO value`. Their names and argument order stay the same. Inside an existing
Task, remove an outer `Task.fromIO` around a Var operation:

```haskell
-- Before
counter <- Task.fromIO (Var.new 0)
-- After
counter <- Var.new 0
```

If the caller is an `IO` entrypoint, move the variable operations into a Task
and run it once at that boundary. A task that cannot fail can use
`Task.runNoErrors`; a fallible task needs the application's existing error
handling. Do not wrap a Task in `Task.fromIO`, discard its errors, or change
shared-variable synchronization while migrating.

### Write one-item batches to durable channels

For existing code that writes one value, keep that behavior by wrapping it
with `Array.wrap`:

| 0.9 code | Replacement |
| --- | --- |
| `DurableChannel.write value channel` | `DurableChannel.write (Array.wrap value) channel` |
| `DurableChannel.checkAndWrite predicate value channel` | `DurableChannel.checkAndWrite predicate (Array.wrap value) channel` |
| `DurableChannel.writeWithIndex makeValue channel` | `DurableChannel.writeWithIndex (\index -> Array.wrap (makeValue index)) channel` |

Reads still return individual values. `writeWithIndex` returns the batch's
starting index. Test write/read order, a predicate that rejects a write, and
index values; adopting larger batches is a separate behavior change.

### Rename JSON constraints and handle subprocess failures

Replace `Json.Decodable value` with `Json.FromJSON value` and
`Json.Encodable value` with `Json.ToJSON value`, including explicit import
lists. Existing JSON encoding/decoding functions retain their names. Keep
fixtures that check the shape of saved or exchanged JSON.

`Subprocess.open` and `Subprocess.openInherit` now return
`Task Subprocess.Error Completion`. If your caller uses `Task Text`, translate
the error at the call boundary, for example:

```haskell
completion <- Subprocess.open executable arguments directory |> Task.mapError toText
```

`executable` is Text, `arguments` is an Array of Text, and `directory` is a
Path. For an app-specific error type, map to its appropriate constructor. Check the
completion's `exitCode` as before: a process exiting unsuccessfully is different
from being unable to launch it (`ProcessError`). Test both a missing executable and a nonzero exit.

### Update direct EventStore users

The new event store saves typed event content, supports batches and streams
reads without loading the whole history at once. If you called the 0.9
`Service.EventStore` directly, update both writes and readers:

| 0.9 API | Current API / required decision |
| --- | --- |
| `EntityId` wrapping a UUID | `EntityName` wrapping text; choose a stable name for each entity kind |
| `StreamId` wrapping a UUID | Text-backed `StreamId`; `toStreamId oldUuid` preserves a UUID as text |
| `InsertionEvent` and `appendToStream` | `InsertionPayload`, `Insertion` and `store.insert` |
| `EventStore` | `EventStore eventType`; `InMemory.new` returns `EventStore Json.Value` inside its Task |
| Plain `Event` with top-level `id`, positions | `Event eventType`; read `metadata.eventId`, `metadata.localPosition`, `metadata.globalPosition` (positions are optional) |
| `Array Event` from reads | `Stream (ReadStreamMessage eventType)` or `Stream (ReadAllMessage eventType)` |
| Subscription callback `Task Error Unit` | Callback `Task Text Unit`; map app errors explicitly |
| `ConcurrencyConflict ...` | `InsertionError ConsistencyCheckFailed` |
| `StreamNotFound streamId` | `StreamNotFound entityName streamId` |
| `Limit Int`, `StreamPosition Int` | `Limit Int64`, `StreamPosition Int64` |

Keep existing UUIDs and the mapping from entity kinds to streams. `EntityName`
is a kind such as `"Cart"`, not a freshly generated ID per write. Import `Service.Event.StreamId` qualified as `StreamId` for
`StreamId.toStreamId`, or use the `toStreamId` method exported by `Service.Event`.
The old event
record contained identifiers and positions but no domain payload: decide what
`eventType` your app will store instead of inventing missing historical content.
`EventStore.castEventStore` adapts a raw `EventStore Json.Value` to a type with
`Json.FromJSON` and `Json.ToJSON` instances.

The old `localPosition` was the expected **next** position. For the first
insertion use `StreamCreation`; when the expected next position is `n > 0`,
use `InsertAfter (StreamPosition (n - 1))`. Also set the first insertion's
`metadata.localPosition` to `Just (StreamPosition n)`. Keep subsequent batch
positions consecutive. Derive `n` from the stream you actually read. Simple checks the
next position; PostgreSQL rejects conflicting stored positions but does not
validate an arbitrary position ahead of the stream tail. Do not invent or
skip positions. Test the stale-write case on the backend your app uses.

For example, in a Task using qualified `Service.Event` as `Event` and
`Service.Event.EventMetadata` as `EventMetadata`, the first write becomes:

```haskell
metadata <- EventMetadata.new
let insertion = Event.Insertion
      { id = existingEventId
      , event = yourEvent
      , metadata = metadata
          { eventId = existingEventId
          , localPosition = Just (Event.StreamPosition 0)
          }
      }
let payload = Event.InsertionPayload
      { streamId = migratedStreamId
      , entityName = Event.EntityName "Cart"
      , insertionType = Event.StreamCreation
      , insertions = Array.wrap insertion
      }
success <- store.insert payload
```

Here `existingEventId` is the UUID you previously supplied, `yourEvent` is the
app's chosen payload, and `migratedStreamId` preserves the old stream identity.
`insert` returns `InsertionSuccess`, with `localPosition` and
`globalPosition`, rather than an Event. Persistence uses `metadata.eventId`;
setting `Insertion.id` alone does not preserve the stored event UUID. The convenience `payloadFromEvents`
generates new IDs and defaults to `AnyStreamState`, which does **not** preserve
an old expected-position check; do not substitute it blindly.

Preserve handling of the outer read `Task Error` before consuming its stream.
For finite reads, `Stream.toArray` collects messages, then
`EventStore.collectStreamEvents` / `collectAllEvents` extracts events. Inspect
`ToxicStreamEvent` / `ToxicAllEvent` (content that could not decode) and
`StreamTerminated` / `Terminated` before filtering: simply extracting events
can hide read failures. Large histories should use `Stream.consume` with
explicit handling of event, checkpoint and failure messages. Update any
custom EventStore implementation for these protocols and its new `close` and
`truncateStream` operations; call `close` during shutdown.

`InMemory.new` remains available and non-persistent. To retain events across
restarts, configure `SimpleEventStore` with a valid `Path` and
`persistent = True`, or configure the PostgreSQL store. This is a storage
choice, not an automatic conversion: the old in-memory store has no disk data
to recover after shutdown. If your app supplied its own storage, export and
validate its identifiers, positions and content before changing formats; this
release provides no general converter for custom stores.

### Verify

After also applying the CLI guide if needed, run `neo build` and `neo test`
from the app root (or its existing Cabal build/test commands if it does not use
Neo). Expect a successful build and passing app tests. Add focused checks for
append order, Var read/write, channel ordering and rejected writes, JSON
round-trips, and subprocess failures where those APIs are used.

If your app uses the `Command` options-parser facade, also test its flags,
environment inputs, help output and invalid-input errors: its parser backend
changed, even though the public facade names remain.

For EventStore users, test first insertion, the next insertion, two competing
writers, a rejected stale write, forward/backward reads, subscription catch-up
and shutdown. Confirm IDs and ordering remain unchanged, and that errors cannot
silently drop events. For persistent stores, restart against a **copy** of data
and verify the same history can be read. Report unresolved storage mappings
before deploying the upgraded app.

<details>
<summary>Copy this prompt to your coding agent</summary>

```text
Migrate Framework from NeoHaskell 0.9.0 to 0.10.0.
Upgrade this application's NeoHaskell 0.9 core/EventStore usage to 0.10. Preserve
behavior, tests, user data, UUIDs and event ordering. Start on a branch; identify
which changes apply before editing.

1. Rewrite old Text.append first second and Array.append first second to
   first |> Text.append second and first |> Array.append second. Review partial
   applications, Collection.append on Array, and folds for order. Appendable
   (++) is unchanged. Test distinct
   values and empty inputs; "butter" followed by "fly" must remain "butterfly".
2. Var.new/get/set now return Task instead of IO. Remove Task.fromIO wrappers
   around them in Task code. At an IO boundary, run a composed Task using the
   app's error policy (Task.runNoErrors only when the error type is Never).
3. DurableChannel.write/checkAndWrite accept Array values. Preserve single
   writes with Array.wrap. writeWithIndex callbacks must return a singleton
   Array; reads remain individual values. Test order, indexes and rejection.
4. Rename Json.Decodable/Encodable constraints and imports to FromJSON/ToJSON.
   Preserve JSON round-trip fixtures. Subprocess.open/openInherit now return
   Task Subprocess.Error Completion: map errors to the caller's type and retain
   exitCode checks. Test missing executables and nonzero exits.
5. For direct EventStore users, replace EntityId with a stable EntityName per
   entity kind and convert old UUID StreamIds with StreamId.toStreamId. Use typed
   Event eventType, InsertionPayload/Insertion and store.insert. Preserve the
   old insertion UUID in Insertion.id and metadata.eventId. Choose actual domain
   content with the owner when old records lack it; never invent historical data.
   Old expected-next position 0 uses StreamCreation; n > 0 uses InsertAfter
   (StreamPosition (n - 1)). Set metadata.localPosition = Just (StreamPosition n)
   and consecutive positions for batches. Derive n from actual stream state,
   never an invented future position; PostgreSQL rejects position collisions
   but does not validate gaps ahead of the tail. Positions and Limit use Int64.
   payloadFromEvents generates new IDs and defaults to AnyStreamState; using it
   unchanged would drop the old concurrency check. insert returns positions.
   Persistence uses metadata.eventId, not Insertion.id alone.
   Read Event IDs/positions through metadata; positions are Maybe values.
   Reads now return Stream messages. Preserve outer Task error handling,
   then handle toxic/terminated messages before
   collectStreamEvents/collectAllEvents; Stream.toArray is only for bounded
   reads. Subscription callbacks return Task Text Unit. Replace old concurrency
   errors with InsertionError ConsistencyCheckFailed and add EntityName to
   StreamNotFound matches. Implement close/truncateStream for custom stores.
6. Run the application's build/tests (neo build and neo test after any CLI
   migration). Exercise stale/conflicting writes, ordering, subscription catch-up
   and shutdown. Use a copy of persistent data for restart verification. The old
   InMemory backend has no persistent data; custom storage has no automatic
   migration. Do not delete data, weaken tests or silently skip decoding errors.

Report changed files, tests and exact outcomes, unresolved API or data mappings,
and any assumptions needing the app owner's decision. Do not deploy or publish.
```

</details>

[Compare changes](https://github.com/neohaskell/NeoHaskell/compare/0.9.0...neo-v0.10.0)

## Legacy history

# Changelog

Entries are **generated from contract-delta specs** (`docs/changes/*.md`) by
`./dev changelog` — do not hand-write them; regenerate instead. A change is
**breaking** iff its spec's `diff signatures` delta removes or changes a
signature line; a breaking entry carries a mandatory migration note (from the
spec's `## User impact`). CI gate: `changelog --check` in `.github/workflows/checks.yml`.

**Release promotion:** at release time, rename the `## [Unreleased]` heading to
`## [X.Y.Z] — YYYY-MM-DD` and add a fresh empty `## [Unreleased]` above it; a
breaking entry in the section forces a major/minor bump per semver. (No release
has been cut yet — everything accrues under Unreleased until the first tag.)

## Legacy development notes

### 008-harden-pipeline-evidence-and-regression-smoke — Change 008: Harden pipeline evidence and regression smoke

No public application API breaks. Contributors get earlier, deterministic failures instead of false-green specs, red tests, stale localization data, or incomparable timing claims. The new benchmark is local/nightly rather than PR-blocking because shared-runner wall-clock noise is not deterministic.

API delta:

- `+ Test.Service.Command.Core: AddItemToCartAfterItemCount :: Uuid -> Uuid -> Int -> AddItemToCartAfterItemCount`
- `+ Test.Service.Command.Core: data AddItemToCartAfterItemCount`
- `+ Test.Service.EventStore.Regression: assertBehavior :: Text -> Bool -> Task Text Unit`
- `+ Test.Service.EventStore.Regression: awaitInsertions :: Int -> InsertBarrier -> Task error Unit`
- `+ Test.Service.EventStore.Regression: barrierBeforeInsert :: InsertBarrier -> EventStore event -> EventStore event`
- `+ Test.Service.EventStore.Regression: data InsertBarrier`
- `+ Test.Service.EventStore.Regression: failFirstWithConsistencyConflict :: EventStore event -> Task error (EventStore event)`
- `+ Test.Service.EventStore.Regression: knownBad :: Text -> Text -> Task error Bool`
- `+ Test.Service.EventStore.Regression: newInsertBarrier :: Task error InsertBarrier`
- `+ Test.Service.EventStore.Regression: recordFetchedRevisions :: forall k state (event :: k) error. EntityFetcher state event -> Task error (EntityFetcher state event, Task error (Array (Maybe StreamPosition)))`
- `+ Test.Service.EventStore.Regression: recordFetches :: forall k state (event :: k) error. EntityFetcher state event -> Task error (EntityFetcher state event, Task error (Array (EntityFetchResult state)))`
- `+ Test.Service.EventStore.Regression: recordInsertions :: EventStore event -> Task error (EventStore event, Task error (Array (InsertionPayload event)))`
- `+ Test.Service.EventStore.Regression: releaseInsertions :: Int -> InsertBarrier -> Task error Unit`
- `+ Test.Service.EventStore.Regression: requireInsertionType :: InsertionType -> EventStore event -> EventStore event`
- `+ Test.Service.EventStore.Regression: seedStream :: EventStore event -> EntityName -> StreamId -> Array event -> Task Text Unit`

### 007-make-cold-start-health-constant-time — Change 007: Make cold-start health constant-time without losing replayed events

**Runtime:** container liveness no longer scales with event-store size. Operators
can probe `/health` for process liveness and `/ready` for traffic readiness
without widening a grace period as the store grows. Replay remains ordered and
complete when live events overlap startup; fixing the bind delay must not trade
a loud crash-loop for silent projection loss.

**Performance:** rebuild changes from one full-log pass per query plus
per-operation pool construction to one paged, entity-filtered pass over a
reused Postgres pool. Entity snapshots prevent repeated full-stream fetches.
Progress is visible through the ADR-0059 field names rather than a silent
multi-minute gap.

**Public Haskell surface:** additive only. `Service.Query.Registry` exposes
`registeredEntityNames :: QueryRegistry -> Array EntityName`; existing callers
need no migration.

**CI:** `.github/workflows/test.yml` exports `POSTGRES_AVAILABLE=true` for the
Postgres-backed suites so the concurrency and pool regressions execute on every
substantive PR.

**Deployment documentation:** restore the deployment guide and lead with a
`startupProbe`/readiness configuration, including explicit
`periodSeconds × failureThreshold` arithmetic and the distinction between
`/health` and `/ready`.

**Deliberately deferred:** production checkpoint-store wiring and query-state
migration remain tracked by #854/#855/#666. SIGTERM cancellation remains #662;
outbound-integration recovery is #856; the missing `X-Query-Status` contract is
#664; Neon scale-to-zero support is #857. None is required to make port binding
constant-time and in-process replay/live overlap gap-free.

API delta:

- `+ Service.Query.Registry: registeredEntityNames :: QueryRegistry -> Array EntityName`

### 006-deterministic-uuid-v5 — Change 006: Add deterministic UUID v5 generation to `Uuid` and the `Decision` monad

**Not breaking.** Three added signatures, no removals, no behavior change to any
existing function. `Decision`'s constructor set is unchanged, so `runDecision`
and the command executor are untouched — existing commands cannot regress.

**New capability for users.** Natural-key entity identity becomes expressible in
the framework:

```haskell
getEntityId :: RegisterProject -> Maybe Uuid
getEntityId command =
  Uuid.generateV5 projectNamespace command.repoPath |> Just
```

so the same normalized path always routes to the same stream, and `decide` sees
`Just entity` on a repeat and can `Decider.reject "already registered"`. Inside
`decide`, other derived ids come from
`Decider.generateDeterministicUuid namespace key`, which reads alongside
`Decider.generateUuid` without a `pure`/`Task.yield` lift (which the dialect
hook bans at the call site anyway).

**Security constraint, carried in the haddock of both functions.** A v5 UUID is
**not** a secret — anyone who knows the namespace and the name reproduces it
exactly, and names drawn from a small space can be brute-forced from a known
namespace. It must never be used for capability tokens, session ids,
password-reset components, or anything else that is unguessable by design;
`Uuid.generate` (random v4) stays the correct choice there. The division of
labour is now explicit: *random for secrets and fresh identity, deterministic for
derived identity.*

**No default namespace.** The issue floated a `uuidFromText :: Text -> Decision Uuid`
convenience with a built-in namespace; it is deliberately not shipped. A
framework-wide default namespace is a global collision domain, and since the
whole premise of the primitive is that the same input *is* the same stream, such
a collision is a data-integrity bug across unrelated aggregates. Callers build a
namespace with `Uuid.fromText`. RFC 4122's predefined namespaces (DNS/URL/OID/X500)
are likewise not re-exported yet — rule of three, and no consumer has asked.

**Testbed effect.** A new demo command `Testbed.Cart.Commands.RegisterCartByKey`
(registered in `Testbed.Cart.Service`) exercises the feature end-to-end, per the
`new-command-machinery` extension point's rule that framework write-side features
get a demo command plus hurl coverage. It is additive: no existing testbed
command, query, or hurl file changes, and no existing expectation is touched.

**Relationship to the abandoned `feat/uuid-v5-decision` branch.** The issue asks
that the pre-existing branch be merged. It is not merged as-is: alongside the
~130 relevant lines it carries ~5000 lines of unrelated tooling
(`.atomicorch/**`, `docs/designs/**`), duplicate ADR trees (`docs/adr/` and
`docs/decisions/`), and an ADR numbered **0055**, which `main` has since assigned
to *declarative integrations with fakes*. Its `Uuid.generateV5` also reaches for
`Data.Text.Encoding` and `Data.ByteString` directly rather than the dialect's
`Text.toBytes`. This change re-lands the wanted API on a clean branch through the
spec gate, with the ADR renumbered to 0073 and the criteria above; the old branch
should be closed rather than merged.

API delta:

- `+ Uuid: generateV5 :: Uuid -> Text -> Uuid`
- `+ Bytes: unpack :: Bytes -> [Word8]`
- `+ Decider: generateDeterministicUuid :: Uuid -> Text -> Decision Uuid`

### 005-thread-query-name-through-query-object-store — Change 005: Thread the real query name through the QueryObjectStore so multiple queries per entity stop colliding  **[BREAKING]**

**Breaking (source-level, in-repo callers updated in this PR).** Three exported
signatures gain a query-name input:

- `createDefinitionWithStore` — its store-factory argument becomes
  `Text -> Task Text (QueryObjectStore query)`. Migration: a factory `f` that
  ignored the name becomes `\_ -> f`; a factory that needs it receives the
  query's `NameOf` as `Text`.
- `QueryObjectStore.Core.createQueryObjectStore` / `Postgres.newFromConfig` —
  each takes the query name as a trailing `Text`. Migration: pass the query
  name (`newFromConfig cfg "my-query"`).

The two in-repo callers — `Application.withQuery` (config-backed path) and
`Definition.createDefinition` (in-memory convenience) — are updated here.
External services that call `createDefinitionWithStore` with a **custom** store
factory must adapt the factory shape; the changelog carries the migration note
(generated from the removed signature lines).

**Runtime behavior.** Before: any app with ≥2 queries over one entity, running
on the Postgres QueryObjectStore, corrupts state across queries and fails their
rebuilds — `withQueryObjectStore` with a Postgres config is unusable for
real multi-query services. After: each query's rows are keyed by its own name,
so distinct queries over the same entity persist independently. In-memory stores
are unaffected — each `InMemory.new` already allocates an independent map, so its
`createQueryObjectStore` ignores the name.

**Testbed:** no acceptance-test change — the collision needs a Postgres backend
with ≥2 queries per entity, which the default testbed app does not wire; covered
at the integration level. The existing `PostgresSpec` single-store tests keep
running (their `mkStore` helper supplies a fixed default query name), so the
refactor's regression surface stays green.

**Wiring coverage (review follow-up):** the store-level isolation criteria
(C1/C2) prove that *manually named* Postgres stores do not collide, but not that
the application actually threads the right name into the store. C4 closes that
gap: it drives `createDefinitionWithStore` with a spy store factory and asserts
the factory is handed `NameOf query`, not the `"__trait__"` sentinel — a fast
`unit` test (no Postgres) that exercises the exact wiring hop the fix adds.

**Checkpoint coexistence (implementation follow-up, C5):** before the fix the
trait's per-instance rows lived under `"__trait__"` while the checkpoint marker
(`Subscriber.rebuildFrom` via `CheckpointStore`, keyed by the reserved nil UUID)
lived under the real `query_name` — two different partitions. Threading the real
name unifies them under one `query_name`, isolated only by `instance_uuid` (real
vs nil). `get`/`atomicUpdate` are unaffected (they use real instance UUIDs), and
`resumeFromCheckpoint`/`deleteStaleHash` stay correct (they filter by
`query_hash`, which trait rows leave empty; `deleteStaleHash` only fires before a
full replay-from-0 that rebuilds those rows). The one place that needed a guard
is `getAll`, which now excludes the nil-UUID marker so a checkpointed query's
`GET /queries/{name}` never surfaces the marker's placeholder state — proven by
C5.

API delta:

- `- Service.QueryObjectStore.Core: createQueryObjectStore :: (QueryObjectStoreConfig config, FromJSON query, ToJSON query) => config -> Task Text (QueryObjectStore query)`
- `+ Service.QueryObjectStore.Core: createQueryObjectStore :: (QueryObjectStoreConfig config, FromJSON query, ToJSON query) => config -> Text -> Task Text (QueryObjectStore query)`
- `- Service.QueryObjectStore.Postgres: newFromConfig :: (FromJSON query, ToJSON query) => PostgresQueryObjectStoreConfig -> Task QueryObjectStoreError (QueryObjectStore query)`
- `+ Service.QueryObjectStore.Postgres: newFromConfig :: (FromJSON query, ToJSON query) => PostgresQueryObjectStoreConfig -> Text -> Task QueryObjectStoreError (QueryObjectStore query)`
- `- Service.Query.Definition: createDefinitionWithStore :: forall query (queryName :: Symbol) (entities :: [Type]). (Query query, ToSchema query, ToJSON query, FromJSON query, queryName ~ NameOf query, entities ~ EntitiesOf query, KnownSymbol queryName, WireEntities entities query) => Task Text (QueryObjectStore query) -> QueryDefinition`
- `+ Service.Query.Definition: createDefinitionWithStore :: forall query (queryName :: Symbol) (entities :: [Type]). (Query query, ToSchema query, ToJSON query, FromJSON query, queryName ~ NameOf query, entities ~ EntitiesOf query, KnownSymbol queryName, WireEntities entities query) => (Text -> Task Text (QueryObjectStore query)) -> QueryDefinition`

### 004-crypto-hmac-sign-verify — Change 004: Add Crypto module with HMAC-SHA256 signWith/verifyWith

None breaking. New public module `Crypto` and new `Bytes.getRandom`
primitive (secure random bytes, mirroring `Int.getRandom`); no existing
signatures change. The `Bytes` newtype now lives in the hidden internal
module `Bytes.Internal` purely to break an import cycle; it is not
importable by applications. The public `Bytes` API is unchanged (`Bytes
(..)` is re-exported as before). `Auth.OAuth2.StateToken` keeps its private
`HmacKey` for now — migrating it onto `Crypto.HmacKey` is a possible
follow-up refactor, deliberately out of scope here. Signature wire format
is lowercase hex (the common webhook header convention, e.g. GitHub/Stripe
style); `verifyWith` is case-insensitive on input.

API delta:

- `+ Crypto: data HmacKey`
- `+ Crypto: hmacKeyFromText :: Text -> Result Text HmacKey`
- `+ Crypto: hmacKeyFromBytes :: Bytes -> Result Text HmacKey`
- `+ Crypto: generateHmacKey :: Task err HmacKey`
- `+ Crypto: signWith :: HmacKey -> Bytes -> Text`
- `+ Crypto: verifyWith :: HmacKey -> Text -> Bytes -> Bool`
- `+ Bytes: getRandom :: Int -> Task w Bytes`

### 003-maintainer-codemap-regeneration — Change 003: Maintainer-triggered codemap regeneration onto a contributor PR

Not breaking. No public signature or wire-format change. New capability for
maintainers only: a manually-dispatched workflow on `main`. Contributors see
their PR branch receive one `chore: regenerate codemap` fast-forward commit after
Nick approves the protected environment; a no-op (codemap already current) leaves
the branch untouched and the run succeeds. Every unsupported or unsafe condition
(maintainer edits disabled, org-owned fork, metadata race, symlink under
`codemap/`, out-of-allowlist manifest/diff, non-fast-forward) fails with an
actionable Actions summary and mutates nothing — **no fallback PR is ever
created**. Testbed: no acceptance-test change — this is CI/tooling with no
HTTP-observable behavior. One-time maintainer setup is **mandatory and
load-bearing**: the `codemap-publish` Environment with **required reviewer Nick**
AND **deployment branches = `main` only**, plus the `CODEMAP_PUBLISH_TOKEN` secret
— a maintainer classic `public_repo` PAT (broad public-repo blast radius
documented; dedicated bot identity recommended; expiry ≤90d; revoke-on-exposure)
— documented in ADR-0070 and the workflow header. Without any of these the
workflow fails closed at `publish`.

### 002-task-control-flow-dialect-rules — Change 002: Enforce Task control-flow dialect — `|> discard`, `Task.when`, `Task.unless`

Not breaking. No public signature or wire-format change — the migrated `if …
pass` blocks and their `Task.when`/`Task.unless` replacements are behaviourally
identical (`Task.when c a` runs `a` iff `c`, `Task.unless c a` runs `a` iff not
`c`, each otherwise doing nothing — exactly like the `if`/`pass` forms). New Task
code is nudged toward the dialect idioms at edit
time (rule 1) and at `./dev lint`/CI (rules 2–3). Existing non-dialect parser
and `Q`-monad code is deliberately preserved via added-lines grandfathering and
a scoped ignore. Testbed: no acceptance-test change — this is a source-dialect
and tooling change with no HTTP-observable behaviour.

### 001-fileupload-dedup-blob-existence-check — Change 001: Verify the blob still exists before returning a dedup match on file upload

Not breaking. No signature or wire-format change; `UploadResponse` still omits
`blobKey` from JSON. Behavior only changes on the failure path: an upload that
previously returned a reference to a missing blob (poisoning the content hash
forever) now re-stores the content and returns a valid reference. The re-stored
bytes are the caller's own uploaded content, matched by the same owner-scoped
content hash, so there is no cross-owner exposure. Testbed: no acceptance-test
change — blob loss cannot be induced over HTTP; covered at the integration
level.

Side effect of making the reproduction executable: `ContentDedupSpec` is listed
in the cabal `other-modules` but was never registered in
`core/test-service/Main.hs`, so its dedup coverage compiled but never ran. This
change registers it, so the regression tests **and** the existing dedup suite
now execute.
