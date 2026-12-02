-- | Record a retained file only after the request permits completion.
module Receipt.RecordReceipt where

import Core
import Decider qualified
import Integration (FileRef)
import Receipt.Core
import Service.Auth (RequestContext)
import Service.Command.Core (TransportsOf)
import Service.CommandExecutor.TH (command)
import Service.Transport.Internal (InternalTransport)

data RecordReceipt = RecordReceipt { documentId :: Uuid, fileRef :: FileRef }

getEntityId :: RecordReceipt -> Maybe Uuid
getEntityId cmd = Just cmd.documentId

decide :: RecordReceipt -> Maybe ReceiptEntity -> RequestContext -> Decision ReceiptEvent
decide cmd existing _ = case existing of
  Nothing -> Decider.reject "Receipt request not found"
  Just receipt ->
    if not receipt.completionAllowed
      then Decider.reject "Receipt completion is held"
      else case receipt.fileRef of
        Nothing -> Decider.acceptExisting [ReceiptRecorded cmd.documentId cmd.fileRef]
        Just ref ->
          if ref == cmd.fileRef
            then Decider.acceptExisting ([] :: Array ReceiptEvent)
            else Decider.reject "Receipt already has a different file"

type instance EntityOf RecordReceipt = ReceiptEntity
type instance TransportsOf RecordReceipt = '[InternalTransport]
command ''RecordReceipt
