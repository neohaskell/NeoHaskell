-- | Configure the application command-line transport.
-- Use 'attach' to register it and 'cli' for the default configuration.
module Transport.Cli (
  CliTransport (..),
  cli,
  attach,
) where

import Service.Transport (TransportTarget)
import Service.Transport qualified as Transport
import Service.Transport.Cli (CliTransport (..), cli)


attach :: (TransportTarget target) => CliTransport -> target -> target
attach transport target = Transport.attachTransport transport target
