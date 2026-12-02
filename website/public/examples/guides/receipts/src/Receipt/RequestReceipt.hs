-- | Authorize an initial receipt job or retry exactly its recorded rendering input.
module Receipt.RequestReceipt where

import Core
import Decider qualified
import Receipt.Core
import Service.Auth (RequestContext (..), UserClaims (..))
import Service.Command.Core (TransportsOf)
import Service.CommandExecutor.TH (command)
import Service.Transport.Web (WebTransport)

data RequestReceipt = RequestReceipt {
  documentId :: Uuid,
  receiptText :: Text,
  holdCompletion :: Bool
}

getEntityId :: RequestReceipt -> Maybe Uuid
getEntityId cmd = Just cmd.documentId

decide :: RequestReceipt -> Maybe ReceiptEntity -> RequestContext -> Decision ReceiptEvent
decide cmd existing ctx = case ctx.user of
  Nothing -> Decider.reject "Sign in to request a receipt"
  Just user -> case existing of
    Nothing -> Decider.acceptNew [ReceiptRequested {
      entityId = cmd.documentId,
      ownerId = user.sub,
      receiptText = cmd.receiptText,
      completionAllowed = not cmd.holdCompletion
    }]
    Just receipt ->
      if receipt.ownerId != user.sub
        then Decider.reject "Receipt belongs to another customer"
        else if receipt.receiptText != cmd.receiptText
          then Decider.reject "Use the recorded receipt input when retrying"
          else Decider.acceptExisting [ReceiptRequested {
            entityId = receipt.documentId,
            ownerId = receipt.ownerId,
            receiptText = receipt.receiptText,
            completionAllowed = receipt.completionAllowed
          }]

type instance EntityOf RequestReceipt = ReceiptEntity
type instance TransportsOf RequestReceipt = '[WebTransport]
command ''RequestReceipt
