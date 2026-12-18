-- The fallback FieldSchemaType instance has a ToSchema constraint on the same type.
{-# LANGUAGE UndecidableInstances #-}

-- | Generate command and query schema instances from their datatype declarations.
module Service.TH.Schema (emitToSchema) where

import Appendable ((++))
import Array qualified
import Basics (Bool (..), fmap, pure)
import Control.Monad qualified as GhcMonad
import Control.Monad.Fail qualified as MonadFail
import Char (Char)
import Data.Proxy (Proxy (..))
import LinkedList qualified
import Language.Haskell.TH.Datatype qualified as Datatype
import Language.Haskell.TH qualified as TH
import Maybe (Maybe (..))
import Schema (FieldSchema (..), Schema (..), ToSchema (..))
import Service.TH.Boilerplate (emitMethodInstanceIfMissing, resolveAliasDatatype)
import Text (Text)
import Text qualified


-- | Emit the same schema as the default Generic instance for a concrete ADT.
emitToSchema :: TH.Name -> TH.Name -> TH.Q [TH.Dec]
emitToSchema className typeName =
  emitMethodInstanceIfMissing className typeName 'toSchema do
    information <- TH.reify typeName
    case information of
      TH.TyConI (TH.DataD _ _ _ _ constructors _) -> reifiedSchema constructors
      TH.TyConI (TH.NewtypeD _ _ _ _ constructor _) -> reifiedSchema [constructor]
      TH.TyConI (TH.TySynD _ _ _) -> do
        (sourceName, concreteType) <- resolveAliasDatatype typeName
        case sourceName of
          Just name -> do
            datatypeInfo <- Datatype.reifyDatatype name
            substitution <- Datatype.unifyTypes [Datatype.datatypeType datatypeInfo, concreteType]
            let constructors = Datatype.datatypeCons datatypeInfo
            let specialize fields = Datatype.applySubstitution substitution fields
            let shapes = LinkedList.map (aliasConstructorShape specialize) constructors
            schemaFromShapes shapes
          Nothing -> schemaFromShapes []
      _ -> MonadFail.fail ("Cannot derive a schema for " ++ TH.nameBase typeName)
 where
  reifiedSchema constructors = do
    shapes <- fmap LinkedList.concat (GhcMonad.mapM constructorShapes constructors)
    schemaFromShapes shapes

  schemaFromShapes shapes =
    -- Generic sums and products append the right branch before the left.
    case LinkedList.reverse shapes of
      [] -> MonadFail.fail ("Cannot derive a schema for an empty type " ++ TH.nameBase typeName)
      [(_, fields)] -> pure (objectSchema fields)
      variants ->
        if LinkedList.all (\(_, fields) -> LinkedList.null fields) variants
          then
            let names = LinkedList.map (\(name, _) -> textExpression name) variants
             in pure (TH.AppE (TH.ConE 'SEnum) (arrayExpression names))
          else
            let schemas = LinkedList.map variantSchema variants
             in pure (TH.AppE (TH.ConE 'SUnion) (arrayExpression schemas))


aliasConstructorShape :: ([TH.Type] -> [TH.Type]) -> Datatype.ConstructorInfo -> ([Char], [([Char], TH.Type)])
aliasConstructorShape specialize constructor = do
  let fieldTypes = specialize (Datatype.constructorFields constructor)
  let fields = case Datatype.constructorVariant constructor of
        Datatype.RecordConstructor selectors -> LinkedList.map2 (\selector fieldType -> (TH.nameBase selector, fieldType)) selectors fieldTypes
        _ -> LinkedList.map (\fieldType -> ("", fieldType)) fieldTypes
  (TH.nameBase (Datatype.constructorName constructor), fields)


constructorShapes :: TH.Con -> TH.Q [([Char], [([Char], TH.Type)])]
constructorShapes constructor =
  case constructor of
    TH.NormalC name fields -> pure (shapes [name] (positionalFields fields))
    TH.RecC name fields -> pure (shapes [name] (namedFields fields))
    TH.InfixC left name right -> pure (shapes [name] (positionalFields [left, right]))
    TH.GadtC names fields _ -> pure (shapes names (positionalFields fields))
    TH.RecGadtC names fields _ -> pure (shapes names (namedFields fields))
    TH.ForallC [] [] inner -> constructorShapes inner
    _ -> MonadFail.fail ("Cannot derive a schema for constructor " ++ TH.pprint constructor)
 where
  shapes names fields = LinkedList.map (\name -> (TH.nameBase name, fields)) names
  positionalFields = LinkedList.map (\(_, fieldType) -> ("", fieldType))
  namedFields = LinkedList.map (\(fieldName, _, fieldType) -> (TH.nameBase fieldName, fieldType))


variantSchema :: ([Char], [([Char], TH.Type)]) -> TH.Exp
variantSchema (name, fields) =
  let schema = case fields of
        [] -> TH.ConE 'SNull
        _ -> objectSchema fields
   in TH.TupE [Just (textExpression name), Just schema]


objectSchema :: [([Char], TH.Type)] -> TH.Exp
objectSchema fields =
  TH.AppE (TH.ConE 'SObject) (arrayExpression (LinkedList.map fieldExpression (LinkedList.reverse fields)))


fieldExpression :: ([Char], TH.Type) -> TH.Exp
fieldExpression (name, fieldType) =
  TH.VarE 'schemaField `TH.AppE` textExpression name `TH.AppE` TH.AppTypeE (TH.ConE 'Proxy) fieldType


arrayExpression :: [TH.Exp] -> TH.Exp
arrayExpression expressions =
  TH.AppE (TH.VarE 'Array.fromLinkedList) (TH.ListE expressions)


textExpression :: [Char] -> TH.Exp
textExpression name =
  TH.AppE (TH.VarE 'Text.fromLinkedList) (TH.LitE (TH.StringL name))


schemaField :: (FieldSchemaType fieldType) => Text -> Proxy fieldType -> FieldSchema
schemaField fieldName field = do
  let fieldSchema = schemaForField field
  let fieldRequired = case fieldSchema of
        SOptional _ -> False
        _ -> True
  FieldSchema {fieldName, fieldSchema, fieldRequired, fieldDescription = ""}


class FieldSchemaType fieldType where
  schemaForField :: Proxy fieldType -> Schema


instance {-# OVERLAPPABLE #-} (ToSchema fieldType) => FieldSchemaType fieldType where
  schemaForField _ = toSchema @fieldType


-- Generic field derivation used the inner schema even if a more specific
-- ToSchema instance was supplied for the outer Maybe.
instance {-# OVERLAPPING #-} (ToSchema inner) => FieldSchemaType (Maybe inner) where
  schemaForField _ = SOptional (toSchema @inner)
