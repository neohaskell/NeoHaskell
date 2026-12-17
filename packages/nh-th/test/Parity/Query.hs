{-# LANGUAGE GADTs #-}

-- | Compare direct query wire formats with their Generic defaults across ADT shapes.
module Parity.Query (spec) where

import Auth.Claims (UserClaims)
import Data.Proxy (Proxy (..))
import GHC.Generics (Generic, Rep)
import Json qualified
import Prelude
import Result (Result (..))
import Record (KnownHash (..))
import Schema (GToSchema (..), ToSchema (..))
import Schema.OpenApi qualified as OpenApi
import Service.AccessControl (AccessError)
import Service.Command.Core (NameOf)
import Service.Query.Core (EntitiesOf, Query (..))
import Service.Query.TH (deriveQuery)
import Test.Hspec
import Text (Text)


canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess _ = Nothing


canView :: Maybe UserClaims -> query -> Maybe AccessError
canView _ _ = Nothing


data Report
  = Pending
  | Report {reportName :: Text, reportCount :: Maybe Int}
  | Batch Int Bool
  deriving stock (Eq)


deriveQuery ''Report []


data Status = Ready | Running
  deriving stock (Eq)


deriveQuery ''Status []


data Empty = Empty
  deriving stock (Eq)


deriveQuery ''Empty []


newtype Count = Count Int
  deriving stock (Eq)


deriveQuery ''Count []


data ExplicitConstructor where
  ExplicitConstructor :: Int -> ExplicitConstructor
  deriving stock (Eq)


deriveQuery ''ExplicitConstructor []


newtype Wrapper a = Wrapper a
  deriving stock (Eq, Show, Generic)


type AliasedQuery = Wrapper Int


deriveQuery ''AliasedQuery []


spec :: Spec
spec = describe "deriveQuery" do
  let checkJson value =
        checkJsonParity
          (Json.genericToJSON Json.defaultOptions)
          (Json.decodeWith (Json.genericParseJSON Json.defaultOptions))
          value
  it "encodes nullary, record, and positional variants with Generic bytes" do
    mapM_ checkJson ([Pending, Report "weekly" (Just 42), Report "daily" Nothing, Batch 5 True] :: [Report])

  it "encodes enum, unit, and newtype queries with Generic bytes" do
    mapM_ checkJson ([Ready, Running] :: [Status])
    checkJson Empty
    checkJson (Count 42)
    checkJson (ExplicitConstructor 42)
    checkJson (Wrapper 42 :: AliasedQuery)

  it "renders the same bytes as the Generic OpenAPI schema for each shape" do
    checkSchema (Proxy @Report)
    checkSchema (Proxy @Status)
    checkSchema (Proxy @Empty)
    checkSchema (Proxy @Count)
    checkSchema (Proxy @ExplicitConstructor)
    checkSchema (Proxy @AliasedQuery)


checkJsonParity ::
  (Eq value, Show value, Json.ToJSON value, Json.FromJSON value) =>
  (value -> Json.Value) ->
  (Json.Value -> Result Text value) ->
  value ->
  Expectation
checkJsonParity encodeLegacy decodeLegacy value = do
  let legacyValue = encodeLegacy value
  let legacyBytes = Json.encodeBytes legacyValue
  Json.encodeBytes value `shouldBe` legacyBytes
  Json.decodeBytes legacyBytes `shouldBe` Ok value
  decodeLegacy legacyValue `shouldBe` Ok value


checkSchema :: forall a. (GToSchema (Rep a), ToSchema a) => Proxy a -> Expectation
checkSchema _ =
  Json.encodeBytes (OpenApi.toOpenApiSchema (toSchema @a))
    `shouldBe` Json.encodeBytes (OpenApi.toOpenApiSchema (gToSchema @(Rep a)))
