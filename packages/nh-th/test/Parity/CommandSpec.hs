-- | Compare direct command codecs and schemas with their Generic defaults.
module Parity.CommandSpec (spec) where

import Decider qualified
import GHC.Generics (Rep)
import Json qualified
import Prelude
import Result (Result (..))
import Record (KnownHash (..))
import Schema (GToSchema (..), ToSchema (..))
import Schema.OpenApi qualified as OpenApi
import Service.Command.Core
import Service.CommandExecutor.TH (deriveCommand)
import Test.Hspec
import Text (Text)
import Uuid (Uuid)


data Counter = Counter
type instance EventOf Counter = ()


instance Entity Counter where
  initialStateImpl = Counter
  updateImpl _ state = state


data ChangeCounter
  = ChangeCounter {amount :: Int, comment :: Maybe Text}
  | ResetCounter
  deriving stock (Eq)


type instance EntityOf ChangeCounter = Counter


getEntityId :: ChangeCounter -> Maybe Uuid
getEntityId _ = Nothing


decide :: ChangeCounter -> Maybe Counter -> RequestContext -> Decision ()
decide _ _ _ = Decider.acceptNew [()]


deriveCommand ''ChangeCounter


spec :: Spec
spec = describe "deriveCommand" do
  it "encodes command variants with the same bytes as the Generic codec" do
    let examples :: [ChangeCounter]
        examples = [ChangeCounter 10 (Just "add"), ChangeCounter (-1) Nothing, ResetCounter]
    mapM_ checkJson examples

  it "renders the same bytes as the Generic OpenAPI schema" do
    Json.encodeBytes (OpenApi.toOpenApiSchema (toSchema @ChangeCounter))
      `shouldBe` Json.encodeBytes (OpenApi.toOpenApiSchema (gToSchema @(Rep ChangeCounter)))


checkJson :: ChangeCounter -> Expectation
checkJson command = do
  let legacyValue = Json.genericToJSON Json.defaultOptions command
  let legacyBytes = Json.encodeBytes legacyValue
  Json.encodeBytes command `shouldBe` legacyBytes
  Json.decodeBytes legacyBytes `shouldBe` Ok command
  Json.decodeWith (Json.genericParseJSON Json.defaultOptions) legacyValue `shouldBe` Ok command
