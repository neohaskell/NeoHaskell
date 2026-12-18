-- | Verify the persisted event metadata decoder through its public JSON API.
module Main (main) where

import DateTime qualified
import Json qualified
import Maybe (Maybe (..))
import Prelude (IO)
import Result (Result (..))
import Result qualified
import Service.Event.EventMetadata (EventMetadata (..))
import Test.Hspec qualified as Hspec
import Text (Text)
import Uuid qualified


main :: IO ()
main = Hspec.hspec do
  Hspec.describe "Persisted event metadata" do
    Hspec.it "reads older records that omit optional tracing and position fields" do
      let record = Json.object
            [ ("eventId", Json.toJSON Uuid.nil)
            , ("createdAt", Json.toJSON (DateTime.fromEpochSeconds 0))
            ]
      Hspec.shouldBe (Json.decode @EventMetadata record)
        (Ok EventMetadata
          { eventId = Uuid.nil
          , createdAt = DateTime.fromEpochSeconds 0
          , relatedUserSub = Nothing
          , correlationId = Nothing
          , causationId = Nothing
          , localPosition = Nothing
          , globalPosition = Nothing
          })

    Hspec.it "rejects a malformed timestamp even when optional fields are absent" do
      let record = Json.object
            [ ("eventId", Json.toJSON Uuid.nil)
            , ("createdAt", Json.toJSON ("yesterday" :: Text))
            ]
      Hspec.shouldSatisfy (Json.decode @EventMetadata record) Result.isErr
