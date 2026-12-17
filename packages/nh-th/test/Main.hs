-- | Run the wire-format compatibility checks for the public TH markers.
module Main (main) where

import Auth.Claims (UserClaims)
import GHC.Generics (Generic, Rep)
import Json qualified
import Parity.Command qualified
import Parity.Config qualified
import Parity.Query qualified
import Prelude (Eq, IO, Int, Maybe (..), Show, (<$>))
import Record (KnownHash (..))
import Result (Result (Ok))
import Schema (GToSchema (..), Schema (..), ToSchema (..))
import Schema.OpenApi qualified as OpenApi
import Service.AccessControl (AccessError)
import Service.Command.Core (NameOf)
import Service.Query.Core (EntitiesOf, Query (..))
import Service.Query.TH (deriveQuery)
import Test.Hspec (describe, hspec, it, shouldBe)
import Text (Text)


canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess _ = Nothing


canView :: Maybe UserClaims -> query -> Maybe AccessError
canView _ _ = Nothing


data family Schedule key


newtype instance Schedule Int = ScheduledHours {hours :: Maybe Int}
  deriving stock (Eq, Show, Generic)


type ScheduleQuery = Schedule Int


deriveQuery ''ScheduleQuery []


data instance Schedule ()
  deriving stock (Eq, Show, Generic)


type EmptyScheduleQuery = Schedule ()


instance ToSchema EmptyScheduleQuery where
  toSchema = SNull


deriveQuery ''EmptyScheduleQuery []


newtype Override number = Override number
  deriving stock (Eq, Show, Generic)


type CustomQuery = Override Int


instance Json.ToJSON CustomQuery where
  toJSON (Override number) = Json.object ["custom" Json..= number]


instance Json.FromJSON CustomQuery where
  parseJSON = Json.withObject "CustomQuery" (\object -> Override <$> object Json..: "custom")


instance ToSchema CustomQuery where
  toSchema = SText


deriveQuery ''CustomQuery []


data Marker = Marker
  deriving stock (Show, Generic)


instance Json.FromJSON Marker


instance Json.ToJSON Marker


instance ToSchema Marker where
  toSchema = SText


instance {-# OVERLAPPING #-} ToSchema (Maybe Marker) where
  toSchema = SInt


newtype Payload value = Payload {marker :: Maybe value}
  deriving stock (Show, Generic)


type OptionalQuery = Payload Marker


deriveQuery ''OptionalQuery []


main :: IO ()
main = hspec do
  Parity.Command.spec
  Parity.Config.spec
  Parity.Query.spec

  describe "deriveQuery for type aliases" do
    it "preserves the data family instance wire format" do
      let query = ScheduledHours (Just 42) :: ScheduleQuery
      let legacyJson = Json.encodeBytes (Json.genericToJSON Json.defaultOptions query)
      Json.encodeBytes query `shouldBe` legacyJson
      Json.decodeBytes legacyJson `shouldBe` Ok query
      Json.encodeBytes (OpenApi.toOpenApiSchema (toSchema @ScheduleQuery))
        `shouldBe` Json.encodeBytes (OpenApi.toOpenApiSchema (gToSchema @(Rep ScheduleQuery)))

    it "rejects JSON for an empty data family instance as the Generic codec does" do
      let direct = Json.decode Json.null :: Result Text EmptyScheduleQuery
      let legacy = Json.decodeWith (Json.genericParseJSON Json.defaultOptions) Json.null
      direct `shouldBe` legacy

    it "preserves user-provided JSON and schema instances" do
      let query = Override 23 :: CustomQuery
      let encoded = Json.object ["custom" Json..= (23 :: Int)]
      Json.encode query `shouldBe` encoded
      Json.decode encoded `shouldBe` Ok query
      toSchema @CustomQuery `shouldBe` SText

    it "preserves Generic optional fields with a custom Maybe schema" do
      Json.encodeBytes (OpenApi.toOpenApiSchema (toSchema @OptionalQuery))
        `shouldBe` Json.encodeBytes (OpenApi.toOpenApiSchema (gToSchema @(Rep OptionalQuery)))
