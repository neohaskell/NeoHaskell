-- | Display physical stock and the stock available to the reserve-policy online command.
module Shop.Queries.StockForDisplay where

import Core
import Service.AccessControl (AccessError, UserClaims, publicAccess, publicView)
import Shop.Core (ShopEntity (..))

data StockForDisplay = StockForDisplay {
  shopId :: Uuid,
  availableMugs :: Int,
  onlineMugs :: Int
}

canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess = publicAccess

canView :: Maybe UserClaims -> StockForDisplay -> Maybe AccessError
canView = publicView

deriveQuery ''StockForDisplay [''ShopEntity]

instance QueryOf ShopEntity StockForDisplay where
  queryId shop = shop.shopId
  combine shop _ = Update StockForDisplay {
    shopId = shop.shopId,
    availableMugs = shop.availableMugs,
    onlineMugs = max 0 (shop.availableMugs - 1)
  }
