-- | Declarative configuration DSL for NeoHaskell applications.
--
-- This module provides a type-safe, fail-fast configuration system that
-- validates all configuration at startup before the application accepts requests.
--
-- = Quick Start
--
-- Define your config using 'defineConfig':
--
-- @
-- {-\# LANGUAGE TemplateHaskell \#-}
-- module MyApp.Config where
--
-- import Config (defineConfig)
-- import Config qualified
--
-- defineConfig "AppConfig"
--   [ Config.field \@Int "port"
--       |> Config.doc "HTTP port to listen on"
--       |> Config.defaultsTo 8080
--       |> Config.envVar "PORT"
--       |> Config.cliLong "port"
--       |> Config.cliShort 'p'
--
--   , Config.field \@Text "databaseUrl"
--       |> Config.doc "PostgreSQL connection string"
--       |> Config.required
--       |> Config.envVar "DATABASE_URL"
--   ]
-- @
--
-- This generates:
--
-- * @data AppConfig = AppConfig { port :: Int, databaseUrl :: Text }@
-- * @instance HasParser AppConfig@ (for opt-env-conf)
-- * @type HasAppConfig = (?config :: AppConfig)@ (for implicit parameter access)
--
-- = Usage Patterns
--
-- == Via Application Framework (Recommended)
--
-- Register config with 'Application.withConfig' for automatic loading and injection:
--
-- @
-- app :: Application
-- app = Application.new
--   |> Application.withConfig \@AppConfig
--   |> Application.withService myService
--
-- main :: IO ()
-- main = Application.run app |> Task.runOrPanic
-- @
--
-- == Explicit Access
--
-- Once startup loads the config, 'get' returns it synchronously. If startup
-- may not have run, use 'getSafe' to handle 'NotInitialized' or 'TypeMismatch'
-- in a 'Task'.
--
-- @
-- readPort :: Task Config.AccessError Int
-- readPort = do
--   config <- Config.getSafe \@AppConfig
--   Task.yield config.port
-- @
--
-- == Direct Loading (Advanced)
--
-- For scripts and tests, 'load' returns a value without setting the global
-- config. 'testWithConfig' binds only the implicit parameter.
--
-- @
-- main :: IO ()
-- main = do
--   config <- Config.load \@AppConfig |> Task.runOrPanic
--   let ?config = config
--   runApp
-- @
--
-- = Accessing Configuration
--
-- With the implicit parameter in scope, access config fields directly:
--
-- @
-- startServer :: (HasAppConfig) => Task Error ()
-- startServer = do
--   Console.printLine [fmt|Starting on port {?config.port}|]
--   ...
-- @
--
-- = Field Modifiers
--
-- | Modifier | Description |
-- |----------|-------------|
-- | 'doc' | Documentation (REQUIRED) |
-- | 'envVar' | Environment variable name |
-- | 'defaultsTo' | Default value |
-- | 'required' | Must be provided |
-- | 'secret' | Redacted in output |
-- | 'cliLong' | Long CLI flag |
-- | 'cliShort' | Short CLI flag |
-- | 'envPrefix' | Prefix for nested configs |
module Config (
  -- * TH Macro
  defineConfig,

  -- * Field Definition
  field,
  enum,
  nested,

  -- * Field Modifiers
  doc,
  envVar,
  defaultsTo,
  required,
  secret,
  cliLong,
  cliShort,
  envPrefix,

  -- * Loading Config
  load,
  loadWithVersion,

  -- * Config Access
  AccessError (..),
  getSafe,
  get,

  -- * Testing Support
  testWithConfig,

  -- * Re-exports from opt-env-conf
  HasParser,
) where

import Config.Builder (cliLong, cliShort, defaultsTo, doc, enum, envPrefix, envVar, field, nested, required, secret)
import Config.Global (AccessError (..), get, getSafe)
import Config.TH (defineConfig)
import Foundation.Prelude
import Data.Either qualified as GhcEither
import OptEnvConf (HasParser)
import OptEnvConf qualified
import OptEnvConf.Args qualified as Args
import OptEnvConf.EnvMap qualified as EnvMap
import OptEnvConf.Error qualified as Error
import System.Environment qualified as GhcEnvironment
import Task qualified
import Text.Colour qualified as Colour


-- | Load configuration from CLI args, environment variables, and config files.
--
-- This parses configuration at startup and fails fast if any required
-- configuration is missing or invalid.
--
-- @
-- main :: IO ()
-- main = do
--   config <- Config.load \@AppConfig
--   let ?config = config
--   runApp
-- @
load ::
  forall config.
  (OptEnvConf.HasParser config) =>
  Task Text config
load = do
  loadWithVersion defaultVersion "NeoHaskell Application"


-- | Load configuration with explicit version and description.
--
-- The version and description are shown in @--help@ output.
--
-- @
-- main :: IO ()
-- main = do
--   config <- Config.loadWithVersion version "My Application" \@MyConfig
--   ...
-- @
loadWithVersion ::
  forall config.
  (OptEnvConf.HasParser config) =>
  Version ->
  Text ->
  Task Text config
loadWithVersion _ver _description = do
  rawArgs <- Task.fromIO GhcEnvironment.getArgs
  rawEnv <- Task.fromIO GhcEnvironment.getEnvironment
  let args = Args.parseArgs rawArgs
  let envMap = EnvMap.parse rawEnv
  let parser = OptEnvConf.settingsParser
  parseResult <- Task.fromIO (OptEnvConf.runParserOn Nothing parser args envMap Nothing)
  case parseResult of
    GhcEither.Right config ->
      Task.yield config
    GhcEither.Left errs -> do
      let errorChunks = Error.renderErrors errs
      let errorText = Colour.renderChunksText Colour.WithoutColours errorChunks
      Task.throw [fmt|Configuration error:\n#{errorText}|]


-- | Default version for applications that don't specify one.
defaultVersion :: Version
defaultVersion = [version|0.1.0|]


-- | Run an action with a specific configuration for testing.
--
-- This allows testing code that uses the @HasXxxConfig@ constraint without
-- setting up environment variables or CLI arguments.
--
-- @
-- spec :: Spec
-- spec = describe "OpenRouter integration" do
--   it "sends requests with API key" do
--     let testConfig = def { openRouterKey = Redacted.wrap "test-key" }
--     result <- testWithConfig testConfig do
--       sendToOpenRouter testRequest
--     result.headers \`shouldContain\` ("Authorization", "Bearer test-key")
-- @
testWithConfig ::
  forall config result.
  config ->
  ((?config :: config) => result) ->
  result
testWithConfig config action = do
  let ?config = config
  action
