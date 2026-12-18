module Service.EventStore.Postgres (
  PostgresEventStore (..),
  attach,
  new,
) where

import Data.Typeable (Typeable)
import Foundation.Prelude
import Json qualified
import Service.Application (CapabilityTarget)
import Service.Application qualified as Application
import Service.EventStore.Core
import Service.EventStore.Postgres.Internal (PostgresEventStore (..))
import Service.EventStore.Postgres.Internal qualified as Internal


-- | Register the PostgreSQL event store using a factory for the application config.
-- Use a factory that takes @()@ when no application config is needed.
attach :: (Typeable config, CapabilityTarget target) => (config -> PostgresEventStore) -> target -> target
attach configure app = Application.withEventStore configure app


new ::
  PostgresEventStore ->
  Task Text (EventStore Json.Value)
new config = Internal.new Internal.defaultOps config
