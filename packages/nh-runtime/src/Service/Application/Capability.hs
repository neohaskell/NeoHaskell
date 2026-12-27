-- | Connect an optional capability to application startup and shutdown.
-- Capability packages use this module to configure their own resources and
-- transports without introducing backend dependencies into the application.
module Service.Application.Capability (
  Capability (..),
  ConfigValue,
  LoadedConfig (..),
  configValue,
  resolveConfig,
  IntegrationStatus (..),
  Resources (..),
  emptyResources,
  getResource,
  setResource,
  TransportRunner,
) where

import Array (Array)
import Basics
import Data.Dynamic (Dynamic)
import Data.Dynamic qualified as Dynamic
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (TypeRep, Typeable, eqT, typeRep)
import Integration qualified
import Map (Map)
import Map qualified
import Maybe (Maybe (..))
import Record qualified
import Service.Query.Subscriber (QuerySubscriber)
import Service.ServiceDefinition.Core (TransportValue)
import Service.Transport (Endpoints)
import Task (Task)
import Task qualified
import Text (Text)


-- | A capability validates static settings before startup, then scopes its
-- acquired resources around the application that uses them.
data Capability = Capability
  { validate :: Map Text TransportValue -> Task Text Unit
  , withResources :: LoadedConfig -> Map Text TransportValue -> Resources -> (Resources -> Task Text Unit) -> Task Text Unit
  }


data ConfigValue value where
  StaticValue :: value -> ConfigValue value
  ConfigValue :: (Typeable config) => (config -> value) -> ConfigValue value


data LoadedConfig
  = NoApplicationConfig
  | RunWithProvidedStore
  | LoadedConfig Dynamic


configValue :: forall config value. (Typeable config) => (config -> value) -> ConfigValue value
configValue select =
  case eqT @config @() of
    Just Refl -> StaticValue (select ())
    Nothing -> ConfigValue select


resolveConfig :: Text -> Text -> LoadedConfig -> ConfigValue value -> Task Text value
resolveConfig builder label loaded value =
  case value of
    StaticValue constant -> Task.yield constant
    ConfigValue select -> case loaded of
      NoApplicationConfig -> Task.throw [fmt|#{builder} requires withConfig when the factory uses the config parameter|]
      RunWithProvidedStore -> Task.throw [fmt|runWith does not support config-dependent #{label}. Use Application.run instead.|]
      LoadedConfig dynamic -> case Dynamic.fromDynamic dynamic of
        Nothing -> Task.throw [fmt|#{builder} expects the type registered with withConfig|]
        Just config -> Task.yield (select config)


-- | The integrations mode exposed by transports that report startup status.
data IntegrationStatus = IntegrationStatus
  { mode :: Text
  , fakes :: Array Text
  }
  deriving (Show, Eq)


type TransportRunner = Resources -> QuerySubscriber -> Endpoints TransportValue -> Task Text Unit


data Resources = Resources
  { actionContext :: Integration.ActionContext
  , dispatchCommand :: Integration.CommandPayload -> Task Text Unit
  , integrationStatus :: Maybe IntegrationStatus
  , customSecretStore :: Bool
  , transportRunners :: Map Text TransportRunner
  , values :: Map TypeRep Dynamic
  }


emptyResources :: Integration.ActionContext -> (Integration.CommandPayload -> Task Text Unit) -> Maybe IntegrationStatus -> Bool -> Resources
emptyResources context dispatch status customStore = Resources
  { actionContext = context
  , dispatchCommand = dispatch
  , integrationStatus = status
  , customSecretStore = customStore
  , transportRunners = Map.empty
  , values = Map.empty
  }


getResource :: forall value. (Typeable value) => Resources -> Maybe value
getResource resources =
  case resources.values |> Map.get (typeRep (Record.Proxy @value)) of
    Nothing -> Nothing
    Just value -> Dynamic.fromDynamic value


setResource :: forall value. (Typeable value) => value -> Resources -> Resources
setResource value resources =
  resources {values = resources.values |> Map.set (typeRep (Record.Proxy @value)) (Dynamic.toDyn value)}
