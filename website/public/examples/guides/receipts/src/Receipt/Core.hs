-- | Keep the stable rendering input and completion gate for one owned receipt job.
module Receipt.Core where

import Core
import Integration (FileRef)
import Uuid qualified

data ReceiptEntity = ReceiptEntity {
  documentId :: Uuid,
  ownerId :: Text,
  receiptText :: Text,
  completionAllowed :: Bool,
  fileRef :: Maybe FileRef
}

data ReceiptEvent
  = ReceiptRequested {
      entityId :: Uuid,
      ownerId :: Text,
      receiptText :: Text,
      completionAllowed :: Bool
    }
  | ReceiptCompletionReleased { entityId :: Uuid }
  | ReceiptRecorded { entityId :: Uuid, fileRef :: FileRef }

deriveEvent ''ReceiptEvent

initialState :: ReceiptEntity
initialState = ReceiptEntity Uuid.nil "" "" False Nothing

update :: ReceiptEvent -> ReceiptEntity -> ReceiptEntity
update event receipt = case event of
  ReceiptRequested identifier owner content allowed -> receipt {
    documentId = identifier,
    ownerId = owner,
    receiptText = content,
    completionAllowed = allowed
  }
  ReceiptCompletionReleased _ -> ReceiptEntity receipt.documentId receipt.ownerId receipt.receiptText True receipt.fileRef
  ReceiptRecorded _ ref -> ReceiptEntity receipt.documentId receipt.ownerId receipt.receiptText receipt.completionAllowed (Just ref)

getEventEntityId :: ReceiptEvent -> Uuid
getEventEntityId event = case event of
  ReceiptRequested identifier _ _ _ -> identifier
  ReceiptCompletionReleased identifier -> identifier
  ReceiptRecorded identifier _ -> identifier

deriveEntity ''ReceiptEntity ''ReceiptEvent
