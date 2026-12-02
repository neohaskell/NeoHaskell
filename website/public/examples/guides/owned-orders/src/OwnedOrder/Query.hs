-- | Return owner-filtered order summaries through the query endpoint policy.
module OwnedOrder.Query where

import Core
import OwnedOrder.Core
import Service.AccessControl (AccessError, UserClaims)
import Service.AccessControl qualified as AccessControl

data OwnedOrderSummary = OwnedOrderSummary {
  orderId :: Uuid,
  ownerId :: Text,
  deliveryNote :: Text,
  status :: Text
}

canAccess :: Maybe UserClaims -> Maybe AccessError
canAccess = AccessControl.authenticatedAccess

canView :: Maybe UserClaims -> OwnedOrderSummary -> Maybe AccessError
canView = AccessControl.ownerOnly (.ownerId)

deriveQuery ''OwnedOrderSummary [''OwnedOrderEntity]

instance QueryOf OwnedOrderEntity OwnedOrderSummary where
  queryId order = order.orderId
  combine order _ = Update OwnedOrderSummary {
    orderId = order.orderId,
    ownerId = order.ownerId,
    deliveryNote = order.deliveryNote,
    status = order.status
  }
