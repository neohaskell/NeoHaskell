-- | Record only the verified subject chosen for this disposable identity check.
module Caller.Core where

import Core
import Uuid qualified

data CallerEntity = CallerEntity { inspectionId :: Uuid, subject :: Text }
data CallerEvent = CallerObserved { entityId :: Uuid, subject :: Text }
deriveEvent ''CallerEvent

initialState :: CallerEntity
initialState = CallerEntity { inspectionId = Uuid.nil, subject = "" }

update :: CallerEvent -> CallerEntity -> CallerEntity
update event _ = case event of
  CallerObserved identifier subject -> CallerEntity identifier subject

getEventEntityId :: CallerEvent -> Uuid
getEventEntityId event = case event of
  CallerObserved identifier _ -> identifier

deriveEntity ''CallerEntity ''CallerEvent
