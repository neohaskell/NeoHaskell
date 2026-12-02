-- | Rebuild independently owned orders from their recorded creation and lifecycle events.
module OwnedOrder.Core where

import Core
import Uuid qualified

data OwnedOrderEntity = OwnedOrderEntity {
  orderId :: Uuid,
  ownerId :: Text,
  deliveryNote :: Text,
  status :: Text
}

data OwnedOrderEvent
  = OwnedOrderOpened { entityId :: Uuid, ownerId :: Text, deliveryNote :: Text }
  | OwnedOrderDispatched { entityId :: Uuid }
  | OwnedOrderCancelled { entityId :: Uuid }

deriveEvent ''OwnedOrderEvent

initialState :: OwnedOrderEntity
initialState = OwnedOrderEntity {
  orderId = Uuid.nil,
  ownerId = "",
  deliveryNote = "",
  status = "missing"
}

update :: OwnedOrderEvent -> OwnedOrderEntity -> OwnedOrderEntity
update event order = case event of
  OwnedOrderOpened identifier owner note -> OwnedOrderEntity {
    orderId = identifier,
    ownerId = owner,
    deliveryNote = note,
    status = "placed"
  }
  OwnedOrderDispatched _ -> order { status = "dispatched" }
  OwnedOrderCancelled _ -> order { status = "cancelled" }

getEventEntityId :: OwnedOrderEvent -> Uuid
getEventEntityId event = case event of
  OwnedOrderOpened identifier _ _ -> identifier
  OwnedOrderDispatched identifier -> identifier
  OwnedOrderCancelled identifier -> identifier

deriveEntity ''OwnedOrderEntity ''OwnedOrderEvent
