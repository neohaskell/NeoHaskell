-- | Store the configuration loaded by the application at startup.
-- Import @Config@ to read it with 'getSafe' or 'get'.
module Config.Global (
  -- * Public API
  AccessError (..),
  getSafe,
  get,

  -- * Internal (for Application.run only)
  setGlobalConfig,
) where

import Appendable ((++))
import Basics
import Data.Dynamic (Dynamic, dynTypeRep, fromDynamic, toDyn)
import Data.Typeable (Typeable)
import Data.Typeable qualified as Typeable
import IO (IO)
import Maybe (Maybe (..))
import Result (Result (..))
import System.IO.Unsafe (unsafePerformIO)
import Task (Task)
import Task qualified
import Text (Text)
import ToText (toText)
import Var (Var)
import Var qualified


-- | Global storage for application config.
--
-- Uses 'unsafePerformIO' which is safe because:
--
-- 1. Config is loaded FIRST before any services start
-- 2. Config is immutable once loaded
-- 3. No race conditions are possible in the startup sequence
{-# NOINLINE globalConfigRef #-}
globalConfigRef :: Var (Maybe Dynamic)
globalConfigRef = unsafePerformIO (Task.runNoErrors (Var.new Nothing))


-- | Why the application configuration could not be read.
data AccessError
  = NotInitialized
  | TypeMismatch {expectedType :: Text, actualType :: Text}
  deriving (Eq, Show)


-- | Read the global configuration each time the task runs.
-- Before startup loads a value, the task fails with 'NotInitialized'.
-- If the registered type differs, 'TypeMismatch' reports only the type names.
--
-- @
-- result <- Config.getSafe \@AppConfig |> Task.asResult
-- @
getSafe :: forall config. (Typeable config) => Task AccessError config
getSafe = do
  stored <- Var.get globalConfigRef
  case stored of
    Nothing -> Task.throw NotInitialized
    Just dyn -> case fromDynamic dyn of
      Just config -> Task.yield config
      Nothing -> do
        let expectedType = Typeable.typeRep (Typeable.Proxy @config) |> toText
        let actualType = dynTypeRep dyn |> toText
        Task.throw TypeMismatch {expectedType, actualType}


-- | Read the configuration synchronously as a pure value.
-- @Application.withConfig \@AppConfig@ registers the parser. During startup,
-- @Application.run@ loads the value into a process-wide @IORef@ before
-- services start. Forcing @Config.get \@AppConfig@ before that write or
-- with the wrong type raises a synchronous @ErrorCall@. This includes
-- tests that never start the application. The value persists after shutdown.
--
-- Prefer 'getSafe' when startup is optional. For an existing expression
-- that uses 'get', force it inside the task to catch the panic as text.
-- With @import Control.Exception qualified as GhcException@, this looks like
--
-- @
-- readPort :: Task Text Int
-- readPort = Task.fromIO (GhcException.evaluate (Config.get \@AppConfig).port)
-- result = readPort |> Task.asResultSafe
-- @
{-# NOINLINE get #-}
get :: forall config. (Typeable config, HasCallStack) => config
get = unsafePerformIO do
  result <- getSafe @config |> Task.runResult
  case result of
    Ok config -> pure config
    Err NotInitialized ->
      panic ("Config.get: Config not initialized. Ensure Application.run has been called with withConfig." ++ configDependentGuidance)
    Err TypeMismatch {expectedType, actualType} ->
      panic [fmt|Config.get: Type mismatch. Expected #{expectedType} but config has type #{actualType}.|]


-- | Guidance text for Config.get errors.
--
-- This constant is used in error messages to provide consistent guidance
-- about the config-dependent API pattern. Update this single location
-- when adding new config-dependent helper functions.
configDependentGuidance :: Text
configDependentGuidance =
  "\n\nIf you need config values to build your Application, use:\n\
  \  |> Application.withEventStore makeEventStoreConfig\n\
  \  |> FileUpload.attach makeFileUploadConfig\n\
  \\n\
  \The config type is inferred from your factory function signature."


-- | Internal: Set the global config.
--
-- This is called by 'Application.run' after loading the config.
-- It should NOT be called directly by user code.
setGlobalConfig :: (Typeable config) => config -> IO ()
setGlobalConfig config = Var.set (Just (toDyn config)) globalConfigRef |> Task.runNoErrors
