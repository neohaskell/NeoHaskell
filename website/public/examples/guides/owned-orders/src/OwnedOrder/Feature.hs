-- | Register the separately named owned-order commands and their owner-filtered query.
module OwnedOrder.Feature (ownedOrderFlow) where

import Service.EventModel
import OwnedOrder.Core
import OwnedOrder.Commands.CreateOwnedOrder (CreateOwnedOrder)
import OwnedOrder.Commands.CancelOwnedOrder (CancelOwnedOrder)
import OwnedOrder.Commands.DispatchOwnedOrder (DispatchOwnedOrder)
import OwnedOrder.Query (OwnedOrderSummary)

ownedOrderFlow :: FeatureAction
ownedOrderFlow = feature "Owned orders" do
  chapter "Customer order lifecycle" do
    slice "Create an owned order" do
      entity @OwnedOrderEntity do
        command @CreateOwnedOrder do
          produces @OwnedOrderEvent
    slice "Cancel an owned order" do
      entity @OwnedOrderEntity do
        command @CancelOwnedOrder do
          produces @OwnedOrderEvent
    slice "Dispatch an owned order" do
      entity @OwnedOrderEntity do
        command @DispatchOwnedOrder do
          produces @OwnedOrderEvent
    slice "Read owned orders" do
      query @OwnedOrderSummary do
        readsFrom @OwnedOrderEntity do
          onEvent @OwnedOrderEvent
