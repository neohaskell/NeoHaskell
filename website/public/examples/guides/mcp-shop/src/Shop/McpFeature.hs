-- | Register the new Mcp commands while retaining the existing stock model.
module Shop.McpFeature (mcpShopFlow) where

import Service.EventModel
import Shop.Commands.OpenMcpShop (OpenMcpShop)
import Shop.Commands.PlaceMcpOrder (PlaceMcpOrder)
import Shop.Core (ShopEntity)
import Shop.Events.ShopOpened qualified as ShopOpened
import Shop.Events.OrderPlaced qualified as OrderPlaced

mcpShopFlow :: FeatureAction
mcpShopFlow = feature "Mcp mug shop" do
  chapter "Sell mugs through Mcp" do
    slice "Open a Mcp shop" do
      entity @ShopEntity do
        command @OpenMcpShop do
          produces @ShopOpened.Event
    slice "Place a Mcp order" do
      entity @ShopEntity do
        command @PlaceMcpOrder do
          produces @OrderPlaced.Event
