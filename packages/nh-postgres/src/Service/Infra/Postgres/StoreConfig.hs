-- | Share connection and pool settings across PostgreSQL stores.
module Service.Infra.Postgres.StoreConfig (PostgresEventStore (..)) where

import Foundation.Prelude
import Service.Infra.Postgres.ConnectionConfig qualified as ConnectionConfig


-- | PostgreSQL event store configuration.
--
-- For config-dependent values, pass a factory function to 'Application.withEventStore':
--
-- @
-- Application.withEventStore makePostgresConfig
-- @
--
-- The config type is inferred from the factory signature. This avoids the
-- chicken-and-egg problem where Config.get panics before Application.run.
data PostgresEventStore = PostgresEventStore
  { host :: Text,
    databaseName :: Text,
    user :: Text,
    password :: Text,
    port :: Int,
    -- | Connection-pool size for the EventStore pool (also shared by the
    -- FileUpload state-store pool). Defaults to 6, sized for Azure Flexible
    -- Server B1ms (~35 usable connections); see ADR-0060 for the aggregate
    -- budget. Raise per deployment tier via this field.
    poolSize :: Int,
    -- WI-5 (#684): optional TLS hardening. Both default to off.
    sslMode :: ConnectionConfig.SslMode,
    sslRootCert :: Maybe Text,
    erasableApplicationScope :: Text
  }
  deriving (Eq, Ord)


-- | Default config: connection-field placeholders plus the ADR-0060 B1ms
-- default pool size of 6. Use record-update syntax to set the real
-- connection fields, e.g. @def { host = "...", databaseName = "..." }@.
instance Default PostgresEventStore where
  def =
    PostgresEventStore
      { host = "",
        databaseName = "",
        user = "",
        password = "",
        port = 5432,
        poolSize = 6,
        sslMode = ConnectionConfig.SslModeUnset,
        sslRootCert = Nothing,
        erasableApplicationScope = ""
      }
