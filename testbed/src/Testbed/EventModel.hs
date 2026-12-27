-- | Describe the domain Features shared by the testbed applications.
module Testbed.EventModel (appEventModel) where

import Service.EventModel (EventModel)
import Service.EventModel qualified as EventModel
import Testbed.Cart.Feature (cartFlow)
import Testbed.Document.Feature (documentFlow)
import Testbed.Erasable.Feature (protectedFlow)
import Testbed.Erasable.Owned.Feature (ownedErasureFlow)
import Testbed.ExternalEffect.Feature (externalEffectFlow)
import Testbed.Meter (meterFlow)
import Testbed.RequestOrigin (requestOriginFlow)
import Testbed.Stock.Feature (stockFlow)


appEventModel :: EventModel
appEventModel = EventModel.eventModel do
  EventModel.appName "Testbed"
  EventModel.features do
    cartFlow
    stockFlow
    documentFlow
    externalEffectFlow
    protectedFlow
    ownedErasureFlow
    requestOriginFlow
    meterFlow
