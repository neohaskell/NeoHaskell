-- Callers choose the command type for commandTool by visible type application.
{-# LANGUAGE AllowAmbiguousTypes #-}
-- | # Integration.CommandRouter routes AI tool calls to application commands
--
-- == Two-Persona Model
--
-- * __Jess (Integration User)__: Configures command routing with pure records.
--   No JSON, no HTTP, no provider details visible.
--
-- * __Nick (Integration Developer)__: Implements 'ToAction' in
--   "Integration.CommandRouter.Internal".
--
-- == Quick Start
--
-- @
-- import Integration qualified
-- import Integration.CommandRouter qualified as CommandRouter
--
-- cartIntegrations :: CartEntity -> CartEvent -> Integration.Outbound
-- cartIntegrations cart event = case event of
--   CustomerAsked question -> Integration.batch
--     [ CommandRouter.route
--         question
--         [ CommandRouter.commandTool \@AddItem
--         , CommandRouter.commandTool \@RemoveItem
--         ]
--         "anthropic/claude-3.5-sonnet"
--         (\\err -> RoutingFailed { cartId = cart.id, error = err })
--         |> Integration.outbound
--     ]
--   _ -> Integration.none
-- @
--
-- == Data Privacy Notice
--
-- The user prompt is sent to third-party AI providers via OpenRouter.
-- Do not include PII, credentials, or confidential business data in prompts
-- unless appropriate data processing agreements are in place.
-- See ADR-0045 for security and privacy considerations.
module Integration.CommandRouter
  ( -- * Request Configuration (Jess's API)
    Request (..)
  , Config (..)
  , CommandTool (..)

    -- * Config Helpers
  , defaultConfig

    -- * Smart Constructors
  , commandTool
  , route
  ) where

import Array (Array)
import Basics
import Data.Proxy (Proxy (..))
import Documented (Documented)
import Documented qualified
import GHC.TypeLits qualified as TypeLits
import Integration.CommandRouter.Internal ()
import Integration.CommandRouter.Types (CommandTool (..), Config (..), Request (..), defaultConfig)
import Integration.CommandRouter.Types qualified as Types
import Json qualified
import Schema (ToSchema)
import Schema qualified
import Schema.JsonSchema qualified
import Service.Command.Core (NameOf)
import Text (Text)
import Text qualified


-- | Extract a tool definition from a command type.
--
-- Uses 'NameOf' for the wire name, 'Documented' for the description,
-- and 'ToSchema' for the JSON Schema. The full tool definition JSON is
-- pre-computed once and stored in 'CommandTool.toolDefinition'.
--
-- For best performance, bind at module level (creates a CAF):
--
-- @
-- addItemTool :: CommandTool
-- addItemTool = CommandRouter.commandTool \@AddItem
-- @
{-# INLINE commandTool #-}
commandTool ::
  forall command name.
  ( ToSchema command
  , Documented command
  , NameOf command ~ name
  , TypeLits.KnownSymbol name
  ) =>
  CommandTool
commandTool = do
  let name = TypeLits.symbolVal (Proxy @name) |> Text.fromLinkedList
  let desc = Documented.description @command
  let schema = Schema.toSchema @command |> Schema.JsonSchema.toJsonSchema
  let description = case desc of
        "" -> name
        d -> d
  let definition =
        Json.object
          [ ("type", Json.toJSON ("function" :: Text))
          , ( "function"
            , Json.object
                [ ("name", Json.toJSON name)
                , ("description", Json.toJSON description)
                , ("parameters", schema)
                ]
            )
          ]
  CommandTool
    { toolName = name
    , toolDescription = description
    , toolDefinition = definition
    }


-- | Smart constructor for a CommandRouter.Request with default config.
--
-- @
-- CommandRouter.route
--   customerMessage
--   [ CommandRouter.commandTool \@AddItem
--   , CommandRouter.commandTool \@RemoveItem
--   ]
--   "anthropic/claude-3.5-sonnet"
--   (\\err -> RoutingFailed { error = err })
-- @
{-# INLINE route #-}
route ::
  forall command.
  Text ->
  Array CommandTool ->
  Text ->
  (Text -> command) ->
  Request command
route prompt tools model onError =
  Request
    { prompt
    , tools
    , model
    , config = Types.defaultConfig
    , onError
    }
