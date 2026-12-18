-- | Check the JSON Schema published for a derived record with nested fields.
module Main (main, Dispatch (..), LineItem (..)) where

import Array (Array)
import Basics (Generic, Int, fmt, (==), (||))
import Json qualified
import Maybe (Maybe)
import Prelude (IO)
import Result (Result (..))
import Schema (ToSchema)
import Schema qualified
import Schema.JsonSchema qualified as JsonSchema
import Test.Hspec qualified as Hspec
import Text (Text)


data LineItem = LineItem
  { label :: Text
  , quantity :: Int
  }
  deriving (Generic)


instance ToSchema LineItem


data Dispatch = Dispatch
  { items :: Array LineItem
  , note :: Maybe Text
  }
  deriving (Generic)


instance ToSchema Dispatch


main :: IO ()
main = Hspec.hspec do
  Hspec.it "publishes optional fields, nested item schemas and required properties" do
    let published = JsonSchema.toJsonSchema (Schema.toSchema @Dispatch)
    let expected (required :: Text) = Json.decodeText @Json.Value [fmt|{
      "type": "object",
      "properties": {
        "items": {
          "type": "array",
          "items": {
            "type": "object",
            "properties": {"label": {"type": "string"}, "quantity": {"type": "integer"}},
            "required": #{required},
            "additionalProperties": false
          }
        },
        "note": {"type": "string"}
      },
      "required": ["items"],
      "additionalProperties": false
    }|]
    -- JSON Schema treats the required names as a set.
    Hspec.shouldSatisfy (Ok published) (\actual ->
      actual == expected "[\"label\", \"quantity\"]"
        || actual == expected "[\"quantity\", \"label\"]")
