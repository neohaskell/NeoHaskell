-- | Register the PostgreSQL event store with an application.
-- Use a constant factory for a static connection or derive it from app config.
module Service.EventStore.Postgres.Application (withPostgresEventStore) where

import Data.Typeable (Typeable)
import Service.Application (CapabilityTarget)
import Service.Application qualified as Application
import Service.EventStore.Postgres (PostgresEventStore)


withPostgresEventStore :: (Typeable config, CapabilityTarget target) => (config -> PostgresEventStore) -> target -> target
withPostgresEventStore configure app = Application.withEventStore configure app
