module Layout.Internal (
  Blueprint (..),
  RenderOptions (..),
  WrapMode (..),
  ToBlueprint (..),
  wrap,
  unwrap,
) where

import Basics
import Data.Functor (Functor)
import Data.Monoid (Monoid (..))
import Data.Semigroup (Semigroup (..))
import Maybe (Maybe (..))
import Prettyprinter qualified as Prettyprinter
import Result (Result (..))
import Text (Text)
import Text qualified


newtype Blueprint annotation
  = Blueprint (Prettyprinter.Doc annotation)
  deriving (Functor)


data RenderOptions = RenderOptions
  { maxWidth :: {-# UNPACK #-} Int
  , ribbonFraction :: {-# UNPACK #-} Float
  , wrapMode :: WrapMode
  }


data WrapMode
  = Balanced
  | Fast
  | Compact
  deriving (Eq, Show, Generic)


class ToBlueprint value where
  toBlueprint :: forall annotation. value -> Blueprint annotation


wrap :: Prettyprinter.Doc annotation -> Blueprint annotation
wrap = Blueprint
{-# INLINE wrap #-}


unwrap :: Blueprint annotation -> Prettyprinter.Doc annotation
unwrap (Blueprint doc) = doc
{-# INLINE unwrap #-}


instance Semigroup (Blueprint annotation) where
  left <> right = wrap (unwrap left <> unwrap right)


instance Monoid (Blueprint annotation) where
  mempty = wrap Prettyprinter.emptyDoc


instance IsString (Blueprint annotation) where
  fromString s = wrap (Prettyprinter.pretty (Text.fromLinkedList s))


instance ToBlueprint Text where
  toBlueprint textValue = wrap (Prettyprinter.pretty textValue)


instance ToBlueprint Int where
  toBlueprint intValue = wrap (Prettyprinter.pretty intValue)


instance ToBlueprint Float where
  toBlueprint floatValue = wrap (Prettyprinter.pretty floatValue)


instance ToBlueprint Bool where
  toBlueprint boolValue =
    if boolValue
      then wrap (Prettyprinter.pretty ("True" :: Text))
      else wrap (Prettyprinter.pretty ("False" :: Text))


instance (ToBlueprint value) => ToBlueprint (Maybe value) where
  toBlueprint maybeValue =
    case maybeValue of
      Nothing -> wrap (Prettyprinter.pretty ("Nothing" :: Text))
      Just v ->
        wrap
          ( Prettyprinter.pretty ("Just " :: Text)
              Prettyprinter.<> unwrap (toBlueprint v)
          )


instance (ToBlueprint error, ToBlueprint value) => ToBlueprint (Result error value) where
  toBlueprint resultValue =
    case resultValue of
      Err e ->
        wrap
          ( Prettyprinter.pretty ("Err " :: Text)
              Prettyprinter.<> unwrap (toBlueprint e)
          )
      Ok v ->
        wrap
          ( Prettyprinter.pretty ("Ok " :: Text)
              Prettyprinter.<> unwrap (toBlueprint v)
          )
