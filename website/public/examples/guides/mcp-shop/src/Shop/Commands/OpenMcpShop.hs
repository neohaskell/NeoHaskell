-- | Open the supplied shop identifier once, with three mugs. Register in Shop.McpFeature.
module Shop.Commands.OpenMcpShop (OpenMcpShop (..), canAccess, getEntityId, decide) where

import Core
import Decider qualified
import Service.AccessControl (AccessError, UserClaims, publicAccess)
import Service.Auth (RequestContext)
import Service.Command.Core (TransportsOf)
import Service.CommandExecutor.TH (command)
import Service.Transport.Mcp (McpTransport)
import Shop.Core
import Shop.Events.ShopOpened qualified as ShopOpened

data OpenMcpShop = OpenMcpShop {
  entityId :: Uuid
}

canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess = publicAccess

getEntityId :: OpenMcpShop -> Maybe Uuid
getEntityId cmd = Just cmd.entityId

decide :: OpenMcpShop -> Maybe ShopEntity -> RequestContext -> Decision ShopEvent
decide cmd entity _ctx = case entity of
  Just _ -> Decider.reject "Shop already exists"
  Nothing ->
    Decider.acceptNew [
      ShopOpened ShopOpened.Event {
        entityId = cmd.entityId,
        openingStock = 3
      }
    ]

type instance EntityOf OpenMcpShop = ShopEntity
type instance TransportsOf OpenMcpShop = '[McpTransport]

command ''OpenMcpShop
