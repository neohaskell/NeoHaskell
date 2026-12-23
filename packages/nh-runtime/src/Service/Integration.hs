-- Select the request type with a type application to attach.
{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Attach typed outbound adapters to an application.
module Service.Integration (attach) where

import Data.Typeable (Typeable)
import Service.Application (CapabilityTarget, IntegrationRegistrationEntry (..))
import Service.Application qualified as Application
import Service.Integration.Adapter (Integration)
import Service.Integration.Adapter qualified as Adapter
import Service.Integration.DispatchRegistry qualified as DispatchRegistry
import TypeName qualified


-- | Register a request type for real, fake, or hybrid dispatch selected at startup.
attach ::
  forall request target.
  ( Integration request
  , Typeable request
  , Typeable (Adapter.Response request)
  , TypeName.Inspectable request
  , CapabilityTarget target
  ) =>
  target ->
  target
attach target = do
  let name = TypeName.reflect @request
  let register selection registry = do
        let dispatch = Adapter.mkDispatcher @request selection
        DispatchRegistry.register @request dispatch registry
  let entry = IntegrationRegistrationEntry {integrationName = name, registerInto = register}
  Application.registerIntegration entry target
