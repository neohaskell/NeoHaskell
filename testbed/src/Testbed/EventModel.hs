-- | Compose testbed Features and configure their shared application runtime.
-- Run 'appEventModel' or 's3AppEventModel' through 'Service.EventModel.Launcher.run'.
module Testbed.EventModel (appEventModel, s3AppEventModel) where

import Service.EventStore.Postgres qualified as Postgres
import Service.FileUpload.FileStateStore.Postgres qualified as PostgresFileStore
import FileUpload qualified
import Result qualified
import Transport.Web (ApiInfo (..))
import Service.EventModel (EventModel)
import Service.EventModel qualified as EventModel
import Service.FileUpload.BlobStore (BlobStoreConfig)
import Service.FileUpload.Core (FileUploadConfig)
import Set qualified as Set
import Testbed.Cart.Feature (cartFlow)
import Testbed.Config (TestbedConfig)
import Testbed.Document.Feature (documentFlow)
import Testbed.Erasable.Feature (protectedFlow)
import Testbed.Erasable.Owned.Feature (ownedErasureFlow)
import Testbed.ExternalEffect.Feature (externalEffectFlow)
import Testbed.Infrastructure (makeFileUploadConfig, makePostgresConfig, makeS3FileUploadConfig)
import Testbed.Meter (meterFlow)
import Testbed.RequestOrigin (requestOriginFlow)
import Testbed.Stock.Feature (stockFlow)
import Transport.Web qualified as Web


appEventModel :: Text -> Int -> EventModel
appEventModel httpHost httpPort = testbedEventModel httpHost httpPort makeFileUploadConfig


s3AppEventModel :: Text -> Int -> EventModel
s3AppEventModel httpHost httpPort = testbedEventModel httpHost httpPort makeS3FileUploadConfig


testbedEventModel ::
  forall blobStoreConfig.
  (BlobStoreConfig blobStoreConfig) =>
  Text ->
  Int ->
  (TestbedConfig -> FileUploadConfig blobStoreConfig) ->
  EventModel
testbedEventModel httpHost httpPort uploadFactory = EventModel.eventModel do
  EventModel.appName "Testbed"
  EventModel.withConfig @TestbedConfig
  EventModel.withCapabilities (Postgres.attach makePostgresConfig)
  EventModel.withCapabilities
    (Web.attach Web.server
      {Web.trustedProxyAddresses = Set.singleton testbedTrustedProxyAddress})
  EventModel.withCapabilities (Web.withHost httpHost)
  EventModel.withCapabilities (Web.withPort httpPort)
  EventModel.withCapabilities (Web.withApiInfo @() (\_ -> testbedApiInfo))
  EventModel.withCapabilities (FileUpload.attachUsing PostgresFileStore.openStateStore uploadFactory)
  EventModel.features do
    cartFlow
    stockFlow
    documentFlow
    externalEffectFlow
    protectedFlow
    ownedErasureFlow
    requestOriginFlow
    meterFlow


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
