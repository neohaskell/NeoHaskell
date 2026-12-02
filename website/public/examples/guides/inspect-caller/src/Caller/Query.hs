-- | Show a disposable identity inspection only to its verified subject.
module Caller.Query where

import Core
import Caller.Core
import Service.AccessControl (AccessError, UserClaims)
import Service.AccessControl qualified as AccessControl

data CallerIdentity = CallerIdentity { inspectionId :: Uuid, subject :: Text }

canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess = AccessControl.authenticatedAccess

canView :: Maybe UserClaims -> CallerIdentity -> Maybe AccessError
canView = AccessControl.ownerOnly (.subject)

deriveQuery ''CallerIdentity [''CallerEntity]

instance QueryOf CallerEntity CallerIdentity where
  queryId caller = caller.inspectionId
  combine caller _ = Update CallerIdentity {
    inspectionId = caller.inspectionId,
    subject = caller.subject
  }
