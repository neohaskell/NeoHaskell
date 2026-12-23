-- | # Service.InboundIntegration.TH
--
-- Derive a typed inbound handler from its module's @workerImpl@ signature.
-- Call 'inboundIntegration' after the worker implementation and its command types.
module Service.InboundIntegration.TH (
  inboundIntegration,
) where

import Appendable ((++))
import Basics
import Control.Monad.Fail qualified as MonadFail
import Language.Haskell.TH.Lib qualified as THLib
import Language.Haskell.TH.Ppr qualified as THPpr
import Language.Haskell.TH.Syntax qualified as THSyntax
import Maybe (Maybe (..))
import Service.CommandExecutor.TH (deriveKnownHash)
import Text (Text)
import Text qualified


-- | Derive 'InboundIntegration', 'NameOf', and the handler hash identity.
--
-- @workerImpl :: Config -> Integration.TypedInbound '[ '(Command, Entity)]@
-- must be in scope. The output list is copied into 'InboundOutputsOf' so the
-- Event Model can check every command and its target.
inboundIntegration :: THSyntax.Name -> THLib.DecsQ
inboundIntegration handlerName = do
  workerName <- THSyntax.lookupValueName "workerImpl"
    >>= required "Missing workerImpl. Define workerImpl :: Config -> Integration.TypedInbound Outputs before inboundIntegration."
  workerInfo <- THSyntax.reify workerName
  (configType, outputsType) <- case workerInfo of
    THSyntax.VarI _ signature _ -> parseWorkerSignature signature
    _ -> MonadFail.fail "Could not inspect workerImpl signature."

  className <- lookupType "InboundIntegration"
  configFamilyName <- lookupType "InboundConfigOf"
  outputsFamilyName <- lookupType "InboundOutputsOf"
  nameFamilyName <- lookupType "NameOf"
  let handlerType = THSyntax.ConT handlerName
  let instanceDeclaration =
        THSyntax.InstanceD Nothing [] (THSyntax.ConT className `THSyntax.AppT` handlerType)
          [ THSyntax.TySynInstD (THSyntax.TySynEqn Nothing (THSyntax.ConT configFamilyName `THSyntax.AppT` handlerType) configType)
          , THSyntax.TySynInstD (THSyntax.TySynEqn Nothing (THSyntax.ConT outputsFamilyName `THSyntax.AppT` handlerType) outputsType)
          , THSyntax.ValD (THSyntax.VarP (THSyntax.mkName "workerImplFor")) (THSyntax.NormalB (THSyntax.VarE workerName)) []
          ]
  let handlerNameText = THSyntax.nameBase handlerName
  let nameDeclaration =
        THSyntax.TySynInstD
          (THSyntax.TySynEqn Nothing (THSyntax.ConT nameFamilyName `THSyntax.AppT` handlerType) (THSyntax.LitT (THSyntax.StrTyLit handlerNameText)))
  hashDeclarations <- deriveKnownHash handlerNameText
  pure ([nameDeclaration, instanceDeclaration] ++ hashDeclarations)


parseWorkerSignature :: THSyntax.Type -> THSyntax.Q (THSyntax.Type, THSyntax.Type)
parseWorkerSignature signature = case signature of
  THSyntax.ForallT _ _ inner -> parseWorkerSignature inner
  THSyntax.SigT inner _ -> parseWorkerSignature inner
  THSyntax.AppT (THSyntax.AppT THSyntax.ArrowT configType) (THSyntax.AppT (THSyntax.ConT inboundType) outputsType)
    | THSyntax.nameBase inboundType == "TypedInbound" -> pure (configType, outputsType)
  _ -> MonadFail.fail [fmt|workerImpl must have type Config -> Integration.TypedInbound Outputs. Found: #{THPpr.pprint signature}|]


lookupType :: Text -> THSyntax.Q THSyntax.Name
lookupType name = do
  result <- THSyntax.lookupTypeName (Text.toLinkedList name)
  required [fmt|Missing #{name}. Import Core before inboundIntegration.|] result


required :: Text -> Maybe value -> THSyntax.Q value
required message result = case result of
  Just value -> pure value
  Nothing -> MonadFail.fail (Text.toLinkedList message)
