-- | Open the supplied shop identifier once, with three mugs. Register in Shop.CliFeature.
module Shop.Commands.OpenCliShop (OpenCliShop (..), canAccess, getEntityId, decide) where

import Core
import Decider qualified
import Service.AccessControl (AccessError, UserClaims, publicAccess)
import Service.Auth (RequestContext)
import Service.Command.Core (TransportsOf)
import Service.CommandExecutor.TH (command)
import Service.Transport.Cli (CliTransport)
import Shop.Core
import Shop.Events.ShopOpened qualified as ShopOpened

data OpenCliShop = OpenCliShop {
  entityId :: Uuid
}

canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess = publicAccess

getEntityId :: OpenCliShop -> Maybe Uuid
getEntityId cmd = Just cmd.entityId

decide :: OpenCliShop -> Maybe ShopEntity -> RequestContext -> Decision ShopEvent
decide cmd entity _ctx = case entity of
  Just _ -> Decider.reject "Shop already exists"
  Nothing ->
    Decider.acceptNew [
      ShopOpened ShopOpened.Event {
        entityId = cmd.entityId,
        openingStock = 3
      }
    ]

type instance EntityOf OpenCliShop = ShopEntity
type instance TransportsOf OpenCliShop = '[CliTransport]

command ''OpenCliShop
