-- | Register the new Cli commands while retaining the existing stock model.
module Shop.CliFeature (cliShopFlow) where

import Service.EventModel
import Shop.Commands.OpenCliShop (OpenCliShop)
import Shop.Commands.PlaceCliOrder (PlaceCliOrder)
import Shop.Core (ShopEntity)
import Shop.Events.ShopOpened qualified as ShopOpened
import Shop.Events.OrderPlaced qualified as OrderPlaced
import Shop.Queries.AvailableStock (AvailableStock)

cliShopFlow :: FeatureAction
cliShopFlow = feature "Cli mug shop" do
  chapter "Sell mugs through Cli" do
    slice "Open a Cli shop" do
      entity @ShopEntity do
        command @OpenCliShop do
          produces @ShopOpened.Event
    slice "Place a Cli order" do
      entity @ShopEntity do
        command @PlaceCliOrder do
          produces @OrderPlaced.Event
    slice "Maintain stock" do
      query @AvailableStock do
        readsFrom @ShopEntity do
          onEvent @ShopOpened.Event
          onEvent @OrderPlaced.Event
