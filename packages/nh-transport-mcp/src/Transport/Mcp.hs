-- | Configure the Model Context Protocol transport over standard input and output.
-- Use 'attach' to register the configured server with the application.
module Transport.Mcp (
  McpTransport (..),
  attach,
) where

import Service.Transport (TransportTarget)
import Service.Transport qualified as Transport
import Service.Transport.Mcp (McpTransport (..))


attach :: (TransportTarget target) => McpTransport -> target -> target
attach transport target = Transport.attachTransport transport target
