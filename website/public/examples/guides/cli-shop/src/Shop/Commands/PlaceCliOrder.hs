-- | Keep the final mug for in-person sales. Register in Shop.CliFeature.
module Shop.Commands.PlaceCliOrder (PlaceCliOrder (..), canAccess, getEntityId, decide) where

import Core
import Decider qualified
import Service.AccessControl (AccessError, UserClaims, publicAccess)
import Service.Auth (RequestContext)
import Service.Command.Core (TransportsOf)
import Service.CommandExecutor.TH (command)
import Service.Transport.Cli (CliTransport)
import Shop.Core
import Shop.Events.OrderPlaced qualified as OrderPlaced

data PlaceCliOrder = PlaceCliOrder {
  entityId :: Uuid
}

canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess = publicAccess

getEntityId :: PlaceCliOrder -> Maybe Uuid
getEntityId cmd = Just cmd.entityId

decide :: PlaceCliOrder -> Maybe ShopEntity -> RequestContext -> Decision ShopEvent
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

type instance EntityOf PlaceCliOrder = ShopEntity
type instance TransportsOf PlaceCliOrder = '[CliTransport]

command ''PlaceCliOrder
