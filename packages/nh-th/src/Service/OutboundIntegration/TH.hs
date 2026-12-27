module Service.OutboundIntegration.TH (
  deriveOutboundIntegration,
  outboundIntegration,
  outboundIntegrationFullEvent,
) where

import Control.Monad.Fail qualified as MonadFail
import Appendable ((++))
import Basics -- HOOK-ALLOW: Core reexports these markers, so TH must use the lower-level prelude.
import EventVariantOf (EventVariantOf)
import Maybe (Maybe (..))
import GHC.Base (String)
import Language.Haskell.TH.Lib qualified as THLib
import Language.Haskell.TH.Ppr qualified as THPpr
import Language.Haskell.TH.Syntax qualified as THSyntax
import Service.CommandExecutor.TH (deriveKnownHash)


-- | Generate OutboundIntegration-related instances for a handler type.
--
-- Usage:
--
-- @
-- data ReserveStockOnItemAdded = ReserveStockOnItemAdded
--
-- type instance EntityOf ReserveStockOnItemAdded = CartEntity
--
-- handleEvent :: CartEntity -> ItemAddedPayload -> Integration.Outbound
-- handleEvent cart payload = Integration.batch [...]
--
-- deriveOutboundIntegration ''ReserveStockOnItemAdded
-- @
--
-- Validates at compile time:
--
-- * 'EntityOf' instance exists for the handler
-- * 'EventOf' resolves from the entity
-- * 'handleEvent' takes the entity and one concrete mapped payload
--
-- Generates:
--
-- * @instance OutboundIntegration HandlerType@ with 'HandledEvent' set
--   to the payload type
-- * @type instance NameOf HandlerType = "HandlerType"@
-- * @instance KnownHash "HandlerType"@
deriveOutboundIntegration :: THSyntax.Name -> THLib.DecsQ
deriveOutboundIntegration handlerName = outboundIntegration handlerName
{-# INLINE deriveOutboundIntegration #-}


-- | Compatibility name for 'deriveOutboundIntegration'.
outboundIntegration :: THSyntax.Name -> THLib.DecsQ
outboundIntegration handlerName = deriveHandler PayloadOnly handlerName


-- | Keep an existing full-event handler explicit while it is migrated.
-- The handler receives every constructor through the identity event mapping.
outboundIntegrationFullEvent :: THSyntax.Name -> THLib.DecsQ
outboundIntegrationFullEvent handlerName = deriveHandler FullEvent handlerName


data HandlerMode = PayloadOnly | FullEvent


deriveHandler :: HandlerMode -> THSyntax.Name -> THLib.DecsQ
deriveHandler mode handlerName = do
  let handlerNameStr = THSyntax.nameBase handlerName

  entityTypeFamilyName <- lookupOrFail "EntityOf"
  entityTypeInstances <- THSyntax.reifyInstances entityTypeFamilyName [THSyntax.ConT handlerName]

  entityType <-
    case entityTypeInstances of
      [] ->
        MonadFail.fail
          [fmt|
ERROR: Missing EntityOf type instance for handler '#{handlerNameStr}'.

Please add: `type instance EntityOf #{handlerNameStr} = YourEntityType`
|]
      (THSyntax.TySynInstD (THSyntax.TySynEqn _ _ (THSyntax.ConT name)) : _) -> pure name
      _ ->
        MonadFail.fail
          [fmt|
ERROR: EntityOf type instance for '#{handlerNameStr}' must be a concrete type.
|]

  let entityTypeStr = THSyntax.nameBase entityType

  eventTypeFamilyName <- lookupOrFail "EventOf"
  eventTypeInstances <- THSyntax.reifyInstances eventTypeFamilyName [THSyntax.ConT entityType]

  eventType <-
    case eventTypeInstances of
      [] ->
        MonadFail.fail
          [fmt|
ERROR: Could not resolve EventOf for entity '#{entityTypeStr}'.

Ensure your entity has: `type instance EventOf #{entityTypeStr} = YourEventType`
|]
      (THSyntax.TySynInstD (THSyntax.TySynEqn _ _ (THSyntax.ConT name)) : _) -> pure name
      _ ->
        MonadFail.fail
          [fmt|
ERROR: EventOf type instance for entity '#{entityTypeStr}' must be a concrete type.
|]

  handleEventName <-
    THSyntax.lookupValueName "handleEvent"
      >>= orError
        [fmt|
ERROR: Missing 'handleEvent' function for handler '#{handlerNameStr}'.

Please add: `handleEvent :: #{entityTypeStr} -> YourPayload -> Integration.Outbound`
|]

  handleEventInfo <- THSyntax.reify handleEventName
  payloadType <- case handleEventInfo of
    THSyntax.VarI _ functionType _ -> do
      let prettyType = THPpr.pprint functionType
      case extractFunctionArgs functionType of
        Just (arg1, arg2) -> do
          let arg1Name = extractConName arg1
          let arg2Name = extractConName arg2
          if arg1Name != Just entityType
            then MonadFail.fail [fmt|ERROR: 'handleEvent' must take #{entityTypeStr} as its first argument. Current: #{prettyType}|]
            else case arg2Name of
              Nothing -> MonadFail.fail [fmt|ERROR: 'handleEvent' must take one concrete event payload as its second argument. Current: #{prettyType}|]
              Just _ -> do
                validatePayload mode eventType arg2
                pure arg2
        Nothing -> do
          MonadFail.fail
            [fmt|
ERROR: 'handleEvent' does not look like a two-argument function.

Expected: #{entityTypeStr} -> YourPayload -> Integration.Outbound
Current:  #{prettyType}
|]
    _ -> MonadFail.fail [fmt|ERROR: Could not inspect 'handleEvent' for handler #{handlerNameStr}.|]

  outboundIntegrationClassName <- lookupOrFail "OutboundIntegration"
  nameOfTypeFamilyName <- lookupOrFail "NameOf"

  let outboundInstance =
        THSyntax.InstanceD
          Nothing
          []
          (THSyntax.ConT outboundIntegrationClassName `THSyntax.AppT` THSyntax.ConT handlerName)
          [ THSyntax.TySynInstD
              ( THSyntax.TySynEqn
                  Nothing
                  (THSyntax.ConT (THSyntax.mkName "HandledEvent") `THSyntax.AppT` THSyntax.ConT handlerName)
                  payloadType
              )
          , THSyntax.ValD
              (THSyntax.VarP (THSyntax.mkName "handleEventImpl"))
              (THSyntax.NormalB (THSyntax.VarE handleEventName))
              []
          , THSyntax.PragmaD (THSyntax.InlineP (THSyntax.mkName "handleEventImpl") THSyntax.Inline THSyntax.FunLike THSyntax.AllPhases)
          ]

  let nameOfInstance =
        THSyntax.TySynInstD
          ( THSyntax.TySynEqn
              Nothing
              (THSyntax.ConT nameOfTypeFamilyName `THSyntax.AppT` THSyntax.ConT handlerName)
              (THSyntax.LitT (THSyntax.StrTyLit handlerNameStr))
          )

  knownHashInstances <- deriveKnownHash handlerNameStr

  pure ([nameOfInstance, outboundInstance] ++ knownHashInstances)


validatePayload :: HandlerMode -> THSyntax.Name -> THSyntax.Type -> THSyntax.Q ()
validatePayload mode eventType payloadType = do
  let eventTypeStr = THSyntax.nameBase eventType
  let payloadTypeStr = THPpr.pprint payloadType
  case mode of
    FullEvent ->
      if extractConName payloadType == Just eventType
        then pure ()
        else MonadFail.fail [fmt|ERROR: outboundIntegrationFullEvent requires #{eventTypeStr} as the second handleEvent argument, but found #{payloadTypeStr}. Use outboundIntegration for a concrete payload.|]
    PayloadOnly -> do
      if extractConName payloadType == Just eventType
        then MonadFail.fail [fmt|ERROR: outboundIntegration requires one concrete event payload, but handleEvent takes the full #{eventTypeStr} event sum. Use outboundIntegrationFullEvent explicitly during migration.|]
        else pure ()
      mappings <- THSyntax.reifyInstances ''EventVariantOf [THSyntax.ConT eventType, payloadType]
      case mappings of
        [] -> MonadFail.fail [fmt|ERROR: No EventVariantOf #{eventTypeStr} #{payloadTypeStr} mapping exists. Generate it with deriveEntityEvents or define both fromVariant and toVariant before outboundIntegration.|]
        _ -> pure ()


-- | Look up a type name or fail with a helpful error.
lookupOrFail :: String -> THSyntax.Q THSyntax.Name
lookupOrFail name = do
  result <- THSyntax.lookupTypeName name
  case result of
    Just n -> pure n
    Nothing ->
      MonadFail.fail
        [fmt|Could not find type: #{name}. Ensure you have `import Core` at the top of your module.|]


-- | Extract a value from Maybe or fail with an error message.
orError :: String -> Maybe value -> THSyntax.Q value
orError errMsg mVal =
  case mVal of
    Just x -> pure x
    Nothing -> MonadFail.fail errMsg


-- | Extract the first two argument types from a function type AST.
--
-- A type @A -> B -> C@ is represented in TH as:
-- @AppT (AppT ArrowT A) (AppT (AppT ArrowT B) C)@
--
-- Returns @Just (A, B)@ for a two-or-more argument function, @Nothing@ otherwise.
extractFunctionArgs :: THSyntax.Type -> Maybe (THSyntax.Type, THSyntax.Type)
extractFunctionArgs ty =
  case ty of
    THSyntax.ForallT _ _ inner -> extractFunctionArgs inner
    THSyntax.AppT (THSyntax.AppT THSyntax.ArrowT arg1) rest ->
      case rest of
        THSyntax.AppT (THSyntax.AppT THSyntax.ArrowT arg2) _ -> Just (arg1, arg2)
        _ -> Nothing
    _ -> Nothing


-- | Extract the 'THSyntax.Name' from a plain constructor type application.
--
-- Handles both bare @ConT name@ and applied types like @ConT name \`AppT\` ...@
-- by stripping any type applications and returning the outermost constructor name.
extractConName :: THSyntax.Type -> Maybe THSyntax.Name
extractConName ty =
  case ty of
    THSyntax.ConT name -> Just name
    THSyntax.AppT inner _ -> extractConName inner
    THSyntax.SigT inner _ -> extractConName inner
    THSyntax.ParensT inner -> extractConName inner
    _ -> Nothing
