-- | Register the new display projection without changing the deployed AvailableStock query.
module Shop.DisplayFeature (displayStockFlow) where

import Service.EventModel
import Shop.Core (ShopEntity)
import Shop.Events.ShopOpened qualified as ShopOpened
import Shop.Events.OrderPlaced qualified as OrderPlaced
import Shop.Queries.StockForDisplay (StockForDisplay)

displayStockFlow :: FeatureAction
displayStockFlow = feature "Display shop stock" do
  chapter "Read available online mugs" do
    slice "Show display stock" do
      query @StockForDisplay do
        readsFrom @ShopEntity do
          onEvent @ShopOpened.Event
          onEvent @OrderPlaced.Event
