-- | Expose completion and the retained reference only to the receipt's owner.
module Receipt.Query where

import Core
import Integration (FileRef)
import Receipt.Core
import Service.AccessControl (AccessError, UserClaims)
import Service.AccessControl qualified as AccessControl

data ReceiptStatus = ReceiptStatus {
  documentId :: Uuid,
  ownerId :: Text,
  completionAllowed :: Bool,
  fileRef :: Maybe FileRef
}

canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess = AccessControl.authenticatedAccess

canView :: Maybe UserClaims -> ReceiptStatus -> Maybe AccessError
canView = AccessControl.ownerOnly (.ownerId)

deriveQuery ''ReceiptStatus [''ReceiptEntity]

instance QueryOf ReceiptEntity ReceiptStatus where
  queryId receipt = receipt.documentId
  combine receipt _ = Update ReceiptStatus {
    documentId = receipt.documentId,
    ownerId = receipt.ownerId,
    completionAllowed = receipt.completionAllowed,
    fileRef = receipt.fileRef
  }
