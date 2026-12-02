-- | Check caller ownership before changing an eligible order's lifecycle.
module OwnedOrder.Commands.DispatchOwnedOrder where

import Core
import Decider qualified
import OwnedOrder.Core
import Service.AccessControl (AccessError)
import Service.AccessControl qualified as AccessControl
import Service.Auth (RequestContext (..), UserClaims (..))
import Service.Command.Core (TransportsOf)
import Service.CommandExecutor.TH (command)
import Service.Transport.Web (WebTransport)

data DispatchOwnedOrder = DispatchOwnedOrder { orderId :: Uuid }

getEntityId :: DispatchOwnedOrder -> Maybe Uuid
getEntityId cmd = Just cmd.orderId

canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess = AccessControl.authenticatedAccess

decide :: DispatchOwnedOrder -> Maybe OwnedOrderEntity -> RequestContext -> Decision OwnedOrderEvent
decide cmd existing ctx = case (existing, ctx.user) of
  (Nothing, _) -> Decider.reject "Order not found"
  (_, Nothing) -> Decider.reject "Sign in to dispatch an order"
  (Just order, Just user) ->
    if order.ownerId != user.sub
      then Decider.reject "This order belongs to another customer"
      else if order.status != "placed"
        then Decider.reject "Order is already dispatched or cancelled"
        else Decider.acceptExisting [OwnedOrderDispatched cmd.orderId]

type instance EntityOf DispatchOwnedOrder = OwnedOrderEntity
type instance TransportsOf DispatchOwnedOrder = '[WebTransport]
command ''DispatchOwnedOrder
