-- | Assemble the testbed with local or S3 blob storage.
module Testbed.Application (application, s3Application) where

import Application (Application)
import Application qualified
import FileUpload qualified
import Result qualified
import Service.EventStore.Postgres qualified as Postgres
import Service.FileUpload.BlobStore (BlobStoreConfig)
import Service.FileUpload.Core (FileUploadConfig)
import Service.FileUpload.FileStateStore.Postgres qualified as PostgresFileStore
import Set qualified as Set
import Testbed.Cart.Core (CartEntity)
import Testbed.Cart.Integrations.EventCounter qualified as EventCounter
import Testbed.Config (TestbedConfig)
import Testbed.EventModel (appEventModel)
import Testbed.Infrastructure (makeFileUploadConfig, makePostgresConfig, makeS3FileUploadConfig)
import Transport.Web (ApiInfo (..))
import Transport.Web qualified as Web


application :: Text -> Int -> Application
application httpHost httpPort = testbedApplication httpHost httpPort makeFileUploadConfig


s3Application :: Text -> Int -> Application
s3Application httpHost httpPort = testbedApplication httpHost httpPort makeS3FileUploadConfig


testbedApplication ::
  forall blobStoreConfig.
  (BlobStoreConfig blobStoreConfig) =>
  Text ->
  Int ->
  (TestbedConfig -> FileUploadConfig blobStoreConfig) ->
  Application
testbedApplication httpHost httpPort uploadFactory =
  Application.fromEventModel appEventModel
    |> Application.withConfig @TestbedConfig
    |> Postgres.attach makePostgresConfig
    |> Web.attach Web.server {Web.trustedProxyAddresses = Set.singleton testbedTrustedProxyAddress}
    |> Web.withHost httpHost
    |> Web.withPort httpPort
    |> Web.withApiInfo @() (\_ -> testbedApiInfo)
    |> FileUpload.attachUsing PostgresFileStore.openStateStore uploadFactory
    |> Application.withOutboundLifecycle @() @CartEntity (\_ -> EventCounter.eventCounterIntegration)


testbedApiInfo :: ApiInfo
testbedApiInfo =
  ApiInfo
    { apiTitle = "Testbed API",
      apiVersion = "1.0.0",
      apiDescription = "Example NeoHaskell application demonstrating event sourcing, CQRS, and integrations"
    }


testbedTrustedProxyAddress :: Web.TrustedProxyAddress
testbedTrustedProxyAddress =
  case Web.trustedProxyAddressFromText "127.0.0.1" of
    Result.Ok address -> address
    Result.Err _ -> panic "Invalid testbed trusted proxy address"
