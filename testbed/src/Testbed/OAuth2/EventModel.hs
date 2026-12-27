-- | Describe account connections, owned erasure, and document generation.
module Testbed.OAuth2.EventModel (oauthEventModel) where

import Service.EventModel (EventModel)
import Service.EventModel qualified as EventModel
import Testbed.AccountConnection.Feature (accountConnectionFlow)
import Testbed.Erasable.Owned.Feature (ownedErasureFlow)
import Testbed.GeneratedPdf.Feature (generatedPdfFlow)


oauthEventModel :: EventModel
oauthEventModel = EventModel.eventModel do
  EventModel.appName "OAuth2 testbed"
  EventModel.features do
    accountConnectionFlow
    ownedErasureFlow
    generatedPdfFlow
