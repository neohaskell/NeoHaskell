-- Select the command list with a type application to inboundOutputNames.
{-# LANGUAGE AllowAmbiguousTypes #-}
-- Let AllowedOutput and CheckOutput recurse over named command targets.
{-# LANGUAGE UndecidableInstances #-}

-- | # Integration
--
-- This module provides the integration pattern for connecting domain events
-- to external systems. Integrations come in two flavors:
--
-- * **Outbound**: React to domain events and trigger external effects
-- * **Inbound**: Listen to external sources and translate to domain commands
--
-- == Two Personas
--
-- The integration API is designed for two distinct users:
--
-- * **Nick (Integration Developer)**: Builds reusable integration packages
--   with HTTP calls, retries, authentication. Implements 'ToAction' instances.
--
-- * **Jess (Integration User)**: Configures integrations by instantiating
--   config records. Never sees 'Task', error handling, or networking code.
--
-- == Usage (Jess's perspective)
--
-- @
-- userIntegrations :: User -> UserEvent -> Integration.Outbound
-- userIntegrations user event = case event of
--   UserRegistered info -> Integration.batch
--     [ Integration.outbound Sendgrid.Email
--         { to = user.email
--         , templateId = "welcome"
--         }
--     ]
--   _ -> Integration.none
-- @
module Integration (
  -- * Outbound Types
  Outbound,
  Action,
  ActionContext (..),
  FileAccessContext (..),
  CreateFileRequest (..),
  FileCreationError (..),
  FileMetadata (..),
  FileRef,

  -- * Provider Registry
  ImmutableProviderRegistry,
  fromMap,
  lookup,
  entries,

  -- * Outbound Construction (Jess's API)
  batch,
  none,
  outbound,

  -- * Typeclass (Nick's API)
  ToAction (..),

  -- * Action Construction (Nick's API)
  action,
  emitCommand,
  noCommand,

  -- * Command Payload Construction
  makeCommandPayload,
  encodeCommand,

  -- * Inbound Types
  Inbound (..),
  InboundConfig (..),
  inbound,
  TypedInbound,
  TypedInboundConfig (..),
  AllowedOutput,
  KnownInboundOutputs,
  typedInbound,
  asInbound,
  inboundCommandNames,

  -- * Errors
  IntegrationError (..),
  CommandPayload (..),

  -- * Testing Utilities
  -- | These functions expose behavior for testing and debugging.
  -- In production, the runtime handles action execution.
  runAction,
  getActions,

  -- * Runtime
  -- | These functions are used by the Application runtime to execute integrations.
  runInbound,
) where

import Array (Array)
import Array qualified
import Auth.OAuth2.Provider (ValidatedOAuth2ProviderConfig)
import Auth.SecretStore (SecretStore)
import ConcurrentMap (ConcurrentMap)
import Lock (Lock)
import Basics
import Bytes (Bytes)
import Data.Kind (Constraint)
import Data.Aeson qualified as GhcAeson
import Data.Proxy (Proxy (..))
import GHC.TypeLits qualified as TypeLits
import Json qualified
import Map (Map)
import Map qualified
import Maybe (Maybe (..))
import Service.Command.Core (NameOf)
import Service.Entity.Core (EntityOf)
import Service.FileUpload.Core (
  CreateFileRequest (..),
  FileAccessError,
  FileCreationError (..),
  FileMetadata (..),
  FileRef,
 )
import Service.EventStore.Core (ErasureResult, ErasureTarget)
import Service.Integration.DispatchRegistry (DispatchRegistry)
import Task (Task)
import Task qualified
import Text (Text)
import Text qualified


-- | Error types for integration failures.
data IntegrationError
  = NetworkError Text
  | AuthenticationError Text
  | ValidationError Text
  | RateLimited Int -- ^ Retry after N seconds
  | PermanentFailure Text
  | UnexpectedError Text
  deriving (Eq, Show)


-- | Type-safe immutable registry of OAuth2 provider configurations.
--
-- The constructor is NOT exported, preventing mutation via pattern matching.
-- Use 'fromMap' to create and 'lookup'/'entries' to read.
--
-- SECURITY: Prevents accidental mutation of provider configs at runtime.
-- Provider configs are set at startup and must not change.
newtype ImmutableProviderRegistry
  = ImmutableProviderRegistry
      { getProviders :: Map Text ValidatedOAuth2ProviderConfig
      }


-- | Create an ImmutableProviderRegistry from a Map.
-- Called once at application startup.
{-# INLINE fromMap #-}
fromMap :: Map Text ValidatedOAuth2ProviderConfig -> ImmutableProviderRegistry
fromMap providers = ImmutableProviderRegistry {getProviders = providers}


-- | Look up a provider by name.
-- Returns Nothing if the provider is not registered.
{-# INLINE lookup #-}
lookup :: Text -> ImmutableProviderRegistry -> Maybe ValidatedOAuth2ProviderConfig
lookup name registry = registry.getProviders |> Map.get name


-- | Get all providers as a list of (name, config) pairs.
{-# INLINE entries #-}
entries :: ImmutableProviderRegistry -> Array (Text, ValidatedOAuth2ProviderConfig)
entries registry = registry.getProviders |> Map.entries


-- | Execution context for actions that need runtime dependencies.
--
-- This is created by Application.run and passed to actions at execution time.
-- OAuth2-aware integrations use 'secretStore' and 'providerRegistry'.
-- File-processing integrations use 'fileAccess'.
data ActionContext = ActionContext
  { secretStore :: SecretStore
  , providerRegistry :: ImmutableProviderRegistry
  , refreshLocks :: ConcurrentMap Text Lock
  -- ^ Per-key mutex map for token refresh operations (#333).
  -- Prevents duplicate concurrent token refreshes for the same provider:userId.
  , fileAccess :: Maybe FileAccessContext
  -- ^ File access context for retrieving uploaded files.
  -- 'Nothing' when file uploads are not enabled in the application.
  , eraseErasableKey :: Maybe (ErasureTarget -> Task IntegrationError ErasureResult)
  , outboundDispatch :: DispatchRegistry
  -- ^ ADR-0055 registry of pre-bound outbound-integration dispatcher closures.
  -- Populated once at startup by 'Application.run' based on the
  -- @--integrations@ CLI flag; read by 'Service.Integration.ShimEmit.emit'.
  -- Defaults to the empty registry in tests and non-integration contexts.
  }


-- | Context for file access from integrations.
--
-- This allows integrations to retrieve file content and metadata and create
-- application-owned retained files.
--
-- The context is populated by 'Application.run' when file uploads
-- are enabled via @FileUpload.attach@.
--
-- @
-- instance ToAction PdfExtract.Request where
--   toAction config = Integration.action \\ctx -> do
--     fileAccess <- case ctx.fileAccess of
--       Nothing -> Task.throw (Integration.ValidationError "File uploads not enabled")
--       Just fa -> Task.yield fa
--     pdfBytes <- fileAccess.retrieveFile config.fileRef
--     -- ... process PDF ...
-- @
data FileAccessContext = FileAccessContext
  { retrieveFile :: FileRef -> Task FileAccessError Bytes
  -- ^ Retrieve file content by FileRef. Integration actions are privileged
  -- and this operation does not check the file owner.
  , getFileMetadata :: FileRef -> Task FileAccessError FileMetadata
  -- ^ Get file metadata (filename, content type, size) without retrieving bytes.
  , createFile :: CreateFileRequest -> Task FileCreationError FileRef
  -- ^ Create or recover a retained file. This privileged operation trusts the
  -- supplied owner. Capture it from an authenticated, authorized command.
  }


-- | Payload for emitting a command from an integration.
data CommandPayload = CommandPayload
  { commandType :: Text
  , commandData :: Json.Value
  }
  deriving (Eq, Generic)


instance Show CommandPayload where
  show _ = "CommandPayload <REDACTED>"


instance Json.FromJSON CommandPayload


instance Json.ToJSON CommandPayload where
  toEncoding = GhcAeson.genericToEncoding GhcAeson.defaultOptions


-- | Internal representation of an action.
newtype ActionInternal = ActionInternal
  { _execute :: ActionContext -> Task IntegrationError (Maybe CommandPayload)
  }


-- | A single outbound action (type-erased).
-- Created by Nick's 'ToAction' instances, used by Jess via 'outbound'.
newtype Action = Action ActionInternal


-- | Collection of outbound actions for a single event.
-- Created by 'batch' or 'none'.
newtype Outbound = Outbound (Array Action)


-- | Typeclass for converting config records to actions.
-- Implemented by Nick in integration packages.
class ToAction config where
  toAction :: config -> Action


-- | Convert a config record to a type-erased action.
-- Used by Jess to wrap config records for 'batch'.
--
-- @
-- Integration.batch
--   [ Integration.outbound Sendgrid.Email { ... }
--   , Integration.outbound Slack.Message { ... }
--   ]
-- @
outbound :: forall config. (ToAction config) => config -> Action
outbound config = toAction config


-- | Collect multiple actions into an 'Outbound' value.
--
-- @
-- cartIntegrations cart event = case event of
--   ItemAdded {} -> Integration.batch
--     [ Integration.outbound Command.Emit { ... }
--     ]
-- @
batch :: Array Action -> Outbound
batch actions = Outbound actions


-- | No integrations for this event.
--
-- @
-- cartIntegrations cart event = case event of
--   CartCreated {} -> Integration.none
--   _ -> Integration.none
-- @
none :: Outbound
none = Outbound Array.empty


-- | Create an action from a Task. Used by Nick in 'ToAction' instances.
--
-- @
-- instance ToAction Email where
--   toAction config = Integration.action \_ctx -> do
--     response <- Http.post "..." |> Http.send
--     Integration.emitCommand (config.onSuccess response)
-- @
action :: (ActionContext -> Task IntegrationError (Maybe CommandPayload)) -> Action
action actionFn = Action (ActionInternal actionFn)


-- | Build a CommandPayload from a command.
--
-- This is the shared implementation used by 'emitCommand', 'encodeCommand',
-- and 'inbound' to ensure consistent payload construction.
--
-- The command type must have a 'NameOf' instance and 'ToJSON' instance.
makeCommandPayload ::
  forall command name.
  (Json.ToJSON command, name ~ NameOf command, TypeLits.KnownSymbol name) =>
  command ->
  CommandPayload
makeCommandPayload cmd = do
  let cmdName = TypeLits.symbolVal (Proxy @name) |> Text.fromLinkedList
  CommandPayload
    { commandType = cmdName
    , commandData = Json.encode cmd
    }


-- | Emit a command as the result of an integration action.
-- The command will be dispatched to the appropriate service.
--
-- The command type must have a NameOf instance (derived via command TH).
--
-- @
-- instance ToAction Email where
--   toAction config = Integration.action \_ctx -> do
--     response <- sendEmail config
--     Integration.emitCommand (config.onSuccess response)
-- @
emitCommand ::
  forall command name.
  (Json.ToJSON command, name ~ NameOf command, TypeLits.KnownSymbol name) =>
  command ->
  Task IntegrationError (Maybe CommandPayload)
emitCommand cmd = Task.yield (Just (makeCommandPayload cmd))


-- | No command to emit. Used when integration doesn't produce a follow-up command.
noCommand :: Task IntegrationError (Maybe CommandPayload)
noCommand = Task.yield Nothing


-- | Encode a command as JSON text in CommandPayload format.
--
-- This is the sync version of 'emitCommand' for use in contexts that need
-- JSON text directly (e.g., OAuth2 callbacks).
--
-- The command type must have a 'NameOf' instance and 'ToJSON' instance.
--
-- __Note__: Token types ('TokenSet', 'AccessToken', 'RefreshToken') have no
-- 'ToJSON' instance by design. Store tokens in SecretStore and pass a
-- reference key in your command instead.
--
-- @
-- -- In OAuth2 callback configuration:
-- onSuccess = \\userId tokens -> do
--   -- First, store tokens securely and get a reference key
--   let tokenKey = SecretStore.storeTokens userId tokens
--   -- Then encode a command with the key (not the tokens)
--   Integration.encodeCommand (OuraTokensStored userId tokenKey)
-- @
encodeCommand ::
  forall command name.
  (Json.ToJSON command, name ~ NameOf command, TypeLits.KnownSymbol name) =>
  command ->
  Text
encodeCommand cmd = Json.encodeText (makeCommandPayload cmd)


-- | Configuration for an inbound integration worker.
data InboundConfig command = InboundConfig
  { run :: (command -> Task IntegrationError Unit) -> Task IntegrationError Unit
  }


-- | An inbound integration worker (type-erased).
newtype Inbound = Inbound InboundInternal


data InboundInternal = InboundInternal
  { _runWorker :: (CommandPayload -> Task IntegrationError Unit) -> Task IntegrationError Unit
  , _declaredCommands :: Maybe (Array Text)
  }


-- | Create an inbound integration from a config.
-- Used by Nick in integration packages.
--
-- @
-- webhook config = Integration.inbound
--   { run = \emit -> do
--       Http.serve "/webhooks/stripe" \request -> do
--         payload <- Stripe.verifyAndParse request
--         emit (config.toCommand payload)
--   }
-- @
inbound ::
  forall command name.
  (Json.ToJSON command, name ~ NameOf command, TypeLits.KnownSymbol name) =>
  InboundConfig command ->
  Inbound
inbound config = do
  let worker =
        InboundInternal
          { _runWorker = \emitPayload ->
              config.run \cmd -> emitPayload (makeCommandPayload cmd)
          , _declaredCommands = Nothing
          }
  Inbound worker


-- | A worker whose complete command and target-entity output set is in its type.
newtype TypedInbound (outputs :: [(Type, Type)]) = TypedInbound Inbound


-- | A worker implementation that may emit only commands declared in @outputs@.
data TypedInboundConfig (outputs :: [(Type, Type)]) = TypedInboundConfig
  { run ::
      (forall command. (AllowedOutput command outputs, Json.ToJSON command, TypeLits.KnownSymbol (NameOf command)) => command -> Task IntegrationError Unit) ->
      Task IntegrationError Unit
  }


type family SameType (left :: Type) (right :: Type) :: Bool where
  SameType value value = 'True
  SameType left right = 'False


-- | Reject a command not listed by the worker, or listed with the wrong entity.
type family AllowedOutput (command :: Type) (outputs :: [(Type, Type)]) :: Constraint where
  AllowedOutput command '[] = TypeLits.TypeError ('TypeLits.Text "Inbound worker emitted undeclared command " 'TypeLits.:<>: 'TypeLits.ShowType command)
  AllowedOutput command ('(listed, entity) ': rest) = CheckOutput (SameType command listed) command entity rest


type family CheckOutput (found :: Bool) (command :: Type) (entity :: Type) (rest :: [(Type, Type)]) :: Constraint where
  CheckOutput 'True command entity rest = (EntityOf command ~ entity)
  CheckOutput 'False command entity rest = AllowedOutput command rest


-- | Reflect every declared command and verify its target and codec at compile time.
class KnownInboundOutputs (outputs :: [(Type, Type)]) where
  inboundOutputNames :: Array Text


instance KnownInboundOutputs '[] where
  inboundOutputNames = Array.empty


instance
  ( EntityOf command ~ entity
  , Json.ToJSON command
  , TypeLits.KnownSymbol (NameOf command)
  , KnownInboundOutputs rest
  ) =>
  KnownInboundOutputs ('(command, entity) ': rest)
  where
  inboundOutputNames =
    inboundOutputNames @rest
      |> Array.push (TypeLits.symbolVal (Proxy @(NameOf command)) |> Text.fromLinkedList)


-- | Build a worker with compile-time output restrictions and startup registration checks.
typedInbound ::
  forall outputs.
  (KnownInboundOutputs outputs) =>
  TypedInboundConfig outputs ->
  TypedInbound outputs
typedInbound (TypedInboundConfig {run = runWorker}) = do
  let worker =
        InboundInternal
          { _runWorker = \emitPayload ->
              runWorker \command -> emitPayload (makeCommandPayload command)
          , _declaredCommands = Just (inboundOutputNames @outputs)
          }
  TypedInbound (Inbound worker)


-- | Adapt a typed worker to the existing Application registration path.
asInbound :: TypedInbound outputs -> Inbound
asInbound (TypedInbound inboundWorker) = inboundWorker


-- | Return the command names a typed worker promises to emit.
-- Legacy single-command workers return 'Nothing' and retain their old behavior.
inboundCommandNames :: Inbound -> Maybe (Array Text)
inboundCommandNames (Inbound worker) = worker._declaredCommands


-- ============================================================================
-- Testing Utilities
-- ============================================================================

-- | Execute an Action and return its result.
--
-- This function exposes the internal Task for testing and debugging.
-- In production, the runtime executes actions and dispatches resulting commands.
--
-- @
-- action <- Integration.outbound myConfig
-- result <- Integration.runAction ctx action
-- case result of
--   Just payload -> -- command was emitted
--   Nothing -> -- no command to emit
-- @
runAction :: ActionContext -> Action -> Task IntegrationError (Maybe CommandPayload)
runAction ctx (Action (ActionInternal execute)) = execute ctx


-- | Extract actions from an Outbound for inspection.
--
-- This function exposes the internal action list for testing and debugging.
-- In production, the runtime iterates over actions automatically.
--
-- @
-- let outbound = Integration.batch [action1, action2]
-- let actions = Integration.getActions outbound
-- Array.length actions  -- 2
-- @
getActions :: Outbound -> Array Action
getActions outbound = case outbound of
  Outbound actions -> actions


-- | Run an inbound integration worker.
--
-- The worker runs indefinitely, calling the emit callback whenever it has
-- a command to dispatch. This function exposes the internal runner for
-- the Application runtime.
--
-- @
-- Integration.runInbound periodicCartCreator dispatchCommand
-- @
runInbound ::
  Inbound ->
  (CommandPayload -> Task IntegrationError Unit) ->
  Task IntegrationError Unit
runInbound inboundIntegration emit = case inboundIntegration of
  Inbound internal -> internal._runWorker emit
