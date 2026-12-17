-- | Select PostgreSQL query storage for an application.
-- This can be used with any event store and transport combination.
module Service.QueryObjectStore.Postgres.Application (withPostgresQueryStore) where

import Service.Application (CapabilityTarget)
import Service.Application qualified as Application
import Service.QueryObjectStore.Postgres (PostgresQueryObjectStoreConfig)


withPostgresQueryStore :: (CapabilityTarget target) => PostgresQueryObjectStoreConfig -> target -> target
withPostgresQueryStore config app = Application.withQueryObjectStore config app
