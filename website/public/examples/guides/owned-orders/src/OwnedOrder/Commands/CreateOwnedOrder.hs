-- | Create a separate order whose owner comes from verified caller claims.
module OwnedOrder.Commands.CreateOwnedOrder where

import Core
import Decider qualified
import OwnedOrder.Core
import Service.AccessControl (AccessError)
import Service.AccessControl qualified as AccessControl
import Service.Auth (RequestContext (..), UserClaims (..))
import Service.Command.Core (TransportsOf)
import Service.CommandExecutor.TH (command)
import Service.Transport.Web (WebTransport)

data CreateOwnedOrder = CreateOwnedOrder { orderId :: Uuid, deliveryNote :: Text }

getEntityId :: CreateOwnedOrder -> Maybe Uuid
getEntityId cmd = Just cmd.orderId

canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess = AccessControl.authenticatedAccess

decide :: CreateOwnedOrder -> Maybe OwnedOrderEntity -> RequestContext -> Decision OwnedOrderEvent
decide cmd existing ctx = case ctx.user of
  Nothing -> Decider.reject "Sign in to create an order"
  Just user -> case existing of
    Just _ -> Decider.reject "Order already exists"
    Nothing -> Decider.acceptNew [OwnedOrderOpened cmd.orderId user.sub cmd.deliveryNote]

type instance EntityOf CreateOwnedOrder = OwnedOrderEntity
type instance TransportsOf CreateOwnedOrder = '[WebTransport]
command ''CreateOwnedOrder
