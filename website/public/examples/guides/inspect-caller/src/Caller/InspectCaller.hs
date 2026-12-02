-- | Capture a verified subject for a new disposable inspection identifier.
module Caller.InspectCaller where

import Core
import Caller.Core
import Decider qualified
import Service.AccessControl (AccessError)
import Service.AccessControl qualified as AccessControl
import Service.Auth (RequestContext (..), UserClaims (..))
import Service.Command.Core (TransportsOf)
import Service.CommandExecutor.TH (command)
import Service.Transport.Web (WebTransport)

data InspectCaller = InspectCaller { inspectionId :: Uuid }

getEntityId :: InspectCaller -> Maybe Uuid
getEntityId cmd = Just cmd.inspectionId

canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess = AccessControl.authenticatedAccess

decide :: InspectCaller -> Maybe CallerEntity -> RequestContext -> Decision CallerEvent
decide cmd existing ctx = case ctx.user of
  Nothing -> Decider.reject "Sign in to inspect your identity"
  Just user -> case existing of
    Just _ -> Decider.reject "Inspection already exists"
    Nothing -> Decider.acceptNew [CallerObserved cmd.inspectionId user.sub]

type instance EntityOf InspectCaller = CallerEntity
type instance TransportsOf InspectCaller = '[WebTransport]
command ''InspectCaller
