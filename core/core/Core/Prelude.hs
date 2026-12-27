-- | Shared language vocabulary for modules below application assembly.
module Core.Prelude (
  module Reexported,
  deriveEntity,
) where

import Foundation.Prelude as Reexported
import Decider as Reexported (CommandResult (..), Decision)
import EventVariantOf as Reexported (EventVariantOf (..), event)
import Schema as Reexported (Schema (..), FieldSchema (..), ToSchema (..))
-- Command's auth method is named 'canExecuteImpl' (paired with 'execute') to
-- coexist with 'Query.canAccessImpl' under one Core re-export.
import Service.Command as Reexported (Command (IsMultiTenant, getEntityIdImpl, decideImpl, canExecuteImpl), NameOf)
import Service.CommandExecutor.TH as Reexported (deriveCommand)
import Service.Entity as Reexported (Entity (..), EntityOf, EventOf)
import Service.Entity.TH (deriveEntity)
import Service.InboundIntegration.Core as Reexported (InboundIntegration (..))
import Service.InboundIntegration.TH as Reexported (inboundIntegration)
import Service.Event as Reexported (InsertionType (..), StreamId, ToStreamId (..))
import Service.Event.TH as Reexported (deriveEvent, deriveEntityEvents)
import Service.OutboundIntegration.Core as Reexported (OutboundIntegration (..))
import Service.OutboundIntegration.TH as Reexported (deriveOutboundIntegration)
import Service.Query as Reexported (EntitiesOf, Query (..), QueryAction (..), QueryOf (..))
import Service.Query.TH as Reexported (deriveQuery)
import Type.Reflection as Reexported (Typeable)
