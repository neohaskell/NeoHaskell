-- | Keep the final mug for in-person sales. Register in Shop.McpFeature.
module Shop.Commands.PlaceMcpOrder (PlaceMcpOrder (..), canAccess, getEntityId, decide) where

import Core
import Decider qualified
import Service.AccessControl (AccessError, UserClaims, publicAccess)
import Service.Auth (RequestContext)
import Service.Command.Core (TransportsOf)
import Service.CommandExecutor.TH (command)
import Service.Transport.Mcp (McpTransport)
import Shop.Core
import Shop.Events.OrderPlaced qualified as OrderPlaced

data PlaceMcpOrder = PlaceMcpOrder {
  entityId :: Uuid
}

canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess = publicAccess

getEntityId :: PlaceMcpOrder -> Maybe Uuid
getEntityId cmd = Just cmd.entityId

decide :: PlaceMcpOrder -> Maybe ShopEntity -> RequestContext -> Decision ShopEvent
decide _cmd entity _ctx = case entity of
  Nothing -> Decider.reject "Shop not found"
  Just shop ->
    if shop.availableMugs <= 0
      then Decider.reject "Sold out"
      else if shop.availableMugs > 1
        then Decider.acceptExisting [
          OrderPlaced OrderPlaced.Event {
            entityId = shop.shopId
          }
        ]
        else Decider.reject "Reserved for in-person sales"

type instance EntityOf PlaceMcpOrder = ShopEntity
type instance TransportsOf PlaceMcpOrder = '[McpTransport]

command ''PlaceMcpOrder
