---
group: platform
component: Framework
impact: breaking
category: Breaking changes
---

## Summary

Applications can now choose their storage, transport and media libraries separately. A project that uses only HTTP integrations no longer needs the PDF and video tools. Existing applications that import these features through the core package need to update their dependencies and imports.

## Migration

For generated projects, update the dependencies in `neo.json`. For hand-written Cabal projects, replace `nhcore:launcher` with `nh-launcher`. Keep `nhcore` for `Core`. Add `nh-runtime` for the event model and `nh-transport-web` for the Web server. Import `Service.EventModel.Authoring` for model declarations and `Service.Transport.Web.Application qualified as WebApp` for Web settings.

Replace `withTransport WebTransport.server` with `WebApp.withTransport WebTransport.server` and `withPort 8080` with `withCapabilities (WebApp.withPort 8080)`. Keep your current port. Apply the same pattern to authentication and OAuth2 settings. Register the state key before the provider.

Add `nh-integration-pdf` for PDF extraction or `nh-integration-video` for audio extraction. Keep any custom tool paths. For uploads, add `nh-file-upload` and `nh-file-upload-web`. Apply `Service.FileUpload.Application.withFileUpload` through `withCapabilities` in the model. Add `nh-file-upload-s3` if you use S3.

### Verify

Run `neo build` and `neo test`. Start the app with `neo run` and check its configured port and storage operations.

## Agent prompt

```text
Check my NeoHaskell app for old core and integration imports. Update neo.json for generated projects or the Cabal dependencies for manual projects. Replace nhcore:launcher with nh-launcher. For Web apps add nh-runtime and nh-transport-web, import Service.EventModel.Authoring and Service.Transport.Web.Application qualified as WebApp, use WebApp.withTransport for Web registration and replace withPort p with withCapabilities (WebApp.withPort p). Keep existing port, auth settings and OAuth2 registration order. Add nh-integration-pdf or nh-integration-video only for the corresponding imports. Preserve storage choices, tool overrides and tests. Run neo build and neo test. Report edits, results and any unresolved imports.
```
