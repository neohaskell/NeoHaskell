-- | Let a receipt's verified owner release an intentionally held completion.
module Receipt.ReleaseReceiptCompletion where

import Core
import Decider qualified
import Receipt.Core
import Service.Auth (RequestContext (..), UserClaims (..))
import Service.Command.Core (TransportsOf)
import Service.CommandExecutor.TH (command)
import Service.Transport.Web (WebTransport)

data ReleaseReceiptCompletion = ReleaseReceiptCompletion { documentId :: Uuid }

getEntityId :: ReleaseReceiptCompletion -> Maybe Uuid
getEntityId cmd = Just cmd.documentId

decide :: ReleaseReceiptCompletion -> Maybe ReceiptEntity -> RequestContext -> Decision ReceiptEvent
decide cmd existing ctx = case (existing, ctx.user) of
  (Nothing, _) -> Decider.reject "Receipt not found"
  (_, Nothing) -> Decider.reject "Sign in to release completion"
  (Just receipt, Just user) ->
    if receipt.ownerId != user.sub
      then Decider.reject "Receipt belongs to another customer"
      else Decider.acceptExisting [ReceiptCompletionReleased cmd.documentId]

type instance EntityOf ReleaseReceiptCompletion = ReceiptEntity
type instance TransportsOf ReleaseReceiptCompletion = '[WebTransport]
command ''ReleaseReceiptCompletion
