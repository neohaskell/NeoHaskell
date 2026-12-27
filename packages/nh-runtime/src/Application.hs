-- Select the application config type with a type application to withConfig.
{-# LANGUAGE AllowAmbiguousTypes #-}
-- Delegate the default EventStoreSelection instance to EventStoreConfig.
{-# LANGUAGE UndecidableInstances #-}

-- | Assemble a runtime around an inspectable Event Model.
module Application (
  Application,
  fromEventModel,
  assemble,
  withConfig,
  withEventStore,
  inMemory,
  jsonLines,
  withQueryObjectStore,
  withTransport,
  withDispatcherConfig,
  withSecretStore,
  withOutboundLifecycle,
) where

import Auth.SecretStore (SecretStore)
import Basics
import Data.Proxy (Proxy)
import Integration.Lifecycle qualified as Lifecycle
import OptEnvConf (HasParser)
import Result (Result (..))
import Service.Application (CapabilityTarget (..), withQueryObjectStore, withTransport)
import Service.Application qualified as RuntimeApplication
import Service.EventModel (EventModel)
import Service.EventModel qualified as EventModel
import Service.EventModel.Types (Chapter (..), CommandRoot (..), Feature (..), Primary (..), Slice (..), ValidatedEventModel (..))
import Service.EventStore (EventStoreConfig)
import Service.EventStore.Simple (inMemory, jsonLines)
import Service.Integration.Dispatcher (DispatcherConfig)
import Service.ServiceDefinition.Core (RunnableCommand (..))
import Service.Transport (TransportTarget (..))
import Text (Text)
import Type.Reflection (Typeable)
import TypeName qualified
import Prelude qualified


data Application = Application
  { model :: EventModel,
    config :: ConfigRegistration,
    settings :: RuntimeApplication.Application -> RuntimeApplication.Application
  }


data ConfigRegistration
  = NoConfig
  | Configured (RuntimeApplication.Application -> RuntimeApplication.Application)
  | DuplicateConfig


fromEventModel :: EventModel -> Application
fromEventModel model = Application model NoConfig Prelude.id


-- | Install the parser first. Queries capture their object store at registration,
-- so apply all settings in declaration order before registering any slices.
assemble :: Application -> Result Text RuntimeApplication.Application
assemble app = case EventModel.validate app.model of
  Err problem -> Err problem
  Ok model -> do
    let register runtime = Prelude.foldl registerFeature (app.settings runtime) model.modelFeatures
    case app.config of
      NoConfig -> Ok (register RuntimeApplication.new)
      Configured install -> Ok (register (install RuntimeApplication.new))
      DuplicateConfig -> Err "application allows at most one withConfig"


withConfig :: forall config. (HasParser config, Typeable config) => Application -> Application
withConfig app = case app.config of
  NoConfig -> app {config = Configured (RuntimeApplication.withConfig @config)}
  _ -> app {config = DuplicateConfig}


configure :: (RuntimeApplication.Application -> RuntimeApplication.Application) -> Application -> Application
configure update app = app {settings = \runtime -> update (app.settings runtime)}


instance CapabilityTarget Application where
  configureCapability update app = configure (RuntimeApplication.configureCapability update) app


instance TransportTarget Application where
  attachTransport transport app = RuntimeApplication.withTransport transport app


withSecretStore :: forall config. (Typeable config) => (config -> SecretStore) -> Application -> Application
withSecretStore factory app = configure (RuntimeApplication.withSecretStore factory) app


withDispatcherConfig :: forall config. (Typeable config) => (config -> DispatcherConfig) -> Application -> Application
withDispatcherConfig factory app = configure (RuntimeApplication.withDispatcherConfig factory) app


withOutboundLifecycle ::
  forall config (entity :: Type) state.
  (Typeable config, TypeName.Inspectable entity) =>
  (config -> Lifecycle.OutboundConfig state) -> Application -> Application
withOutboundLifecycle factory app = configure (RuntimeApplication.withOutboundLifecycle @config @entity factory) app


-- | Select a ready-to-use store or a factory that uses application configuration.
class EventStoreSelection selection where
  withEventStore :: selection -> Application -> Application


instance {-# OVERLAPPABLE #-} (EventStoreConfig store) => EventStoreSelection store where
  withEventStore store app = RuntimeApplication.withEventStore @() (\_ -> store) app


instance (Typeable config, EventStoreConfig store) => EventStoreSelection (config -> store) where
  withEventStore factory app = RuntimeApplication.withEventStore factory app


registerFeature :: RuntimeApplication.Application -> Feature -> RuntimeApplication.Application
registerFeature application selected = Prelude.foldl registerChapter application selected.featureChapters


registerChapter :: RuntimeApplication.Application -> Chapter -> RuntimeApplication.Application
registerChapter application selected = Prelude.foldl registerSlice application selected.chapterSlices


registerSlice :: RuntimeApplication.Application -> Slice -> RuntimeApplication.Application
registerSlice application (Slice _ primary _) = case primary of
  StateChange _ (CommandRoot (_ :: Proxy command) _) ->
    RuntimeApplication.withServiceRunner (commandRunner @command) application
  StateView (_ :: Proxy query) sources published ->
    RuntimeApplication.withQuerySourcesOnly @query published (Prelude.map EventModel.sourceSubscription sources) application
  OutboundTranslation (_ :: Proxy handler) _ -> RuntimeApplication.withOutbound @handler application
  InboundTranslation (_ :: Proxy handler) _ -> RuntimeApplication.withInboundHandler @handler application
