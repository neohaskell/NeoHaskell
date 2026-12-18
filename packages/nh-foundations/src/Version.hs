{-# OPTIONS_GHC -Wno-orphans #-}

module Version (
  Version,
  version,
  parse,
  toText,
) where

import Array qualified
import Basics
import Control.Monad.Fail qualified as GhcFail
import Data.List qualified as GhcList
import Data.Version (Version (..))
import Data.Version qualified
import GHC.Real qualified as GhcReal
import Language.Haskell.TH qualified as TH
import Language.Haskell.TH.Quote (QuasiQuoter (..))
import Language.Haskell.TH.Quote qualified as Quote
import Language.Haskell.TH.Syntax qualified as THSyntax
import Mappable qualified
import Maybe (Maybe (..))
import Text (Text)
import Text qualified
import Text.ParserCombinators.ReadP qualified as ReadP
import ToText qualified


instance THSyntax.Lift Version where
  lift (Version branch tags) =
    TH.appE
      (TH.conE 'Version)
      ( branch
          |> Mappable.map (GhcReal.fromIntegral .> TH.integerL)
          |> Mappable.map TH.litE
          |> TH.listE
      )
      `TH.appE` ( tags
                    |> Mappable.map TH.stringL
                    |> Mappable.map TH.litE
                    |> TH.listE
                )
  liftTyped (Version branch tags) =
    THSyntax.unsafeCodeCoerce (THSyntax.lift (Version branch tags))


-- | Smart text constructor for versions.
--
-- Example:
--
-- @
-- let ver = [version|0.0.0-alpha|]
-- @
--
-- This will create a version with branch [0, 0, 0] and tags ["alpha"].
version :: Quote.QuasiQuoter
version =
  QuasiQuoter
    { quoteExp = \input -> parseVersionExp (Text.fromLinkedList input),
      quotePat = \_ -> GhcFail.fail "Versions can only be used as expressions",
      quoteType = \_ -> GhcFail.fail "Versions can only be used as expressions",
      quoteDec = \_ -> GhcFail.fail "Versions can only be used as expressions"
    }


-- | Parse a version from a Text.
--
-- Example:
--
-- > Version.parse "0.0.0-alpha"
-- Just (Version [0, 0, 0] ["alpha"])
parse :: Text -> Maybe Version
parse input =
  case ReadP.readP_to_S Data.Version.parseVersion (Text.toLinkedList input) of
    [] -> Nothing
    parses ->
      case GhcList.find (\(_, remaining) -> remaining == "") parses of
        Just (v, "") -> Just v
        _ -> Nothing


parseVersionExp :: Text -> TH.Q TH.Exp
parseVersionExp input =
  case ReadP.readP_to_S Data.Version.parseVersion (Text.toLinkedList input) of
    [] -> GhcFail.fail "Invalid version format: no valid parse"
    parses ->
      case GhcList.find (\(_, remaining) -> remaining == "") parses of
        Just (v, "") -> [|v|]
        _ -> GhcFail.fail "Invalid version format, must be in the form A.B.C-XYZ"


toText :: Version -> Text
toText (Version branch tags) = do
  let textTags =
        Array.fromLinkedList tags
          |> Array.map Text.fromLinkedList
          |> Text.joinWith "-"
  let textBranch =
        Array.fromLinkedList branch
          |> Array.map ToText.toText
          |> Text.joinWith "."
  [textBranch, textTags]
    |> Array.dropIf Text.isEmpty
    |> Text.joinWith "-"
