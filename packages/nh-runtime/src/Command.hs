module Command (
  OptionsParser,
  CommandOptions (..),
  PathConfig (..),
  TextConfig (..),
  text,
  path,
  parseWith,
  json,
  flag,
  parseHandler,
  parseRoot,
  commands,
  map,
  fromSchema,
  fromFieldSchema,
) where

import Appendable ((++))
import Array (Array)
import Array qualified
import Basics
import Char (Char)
import Console qualified
import Control.Applicative (Applicative)
import Control.Applicative qualified as Applicative
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as GhcAesonKey
import Data.Either (Either)
import Data.Either qualified as GhcEither
import Data.Functor (Functor)
import Data.Functor qualified as Functor
import Data.Version (Version)
import Default (Default (..), defaultValue)
import LinkedList (LinkedList)
import LinkedList qualified
import Mappable qualified
import Maybe (Maybe (..))
import OptEnvConf qualified
import OptEnvConf.Args qualified as Args
import OptEnvConf.Doc qualified as Docs
import OptEnvConf.EnvMap qualified as EnvMap
import OptEnvConf.Error qualified as GhcOptError
import Text.Colour qualified as GhcColour
import Path (Path)
import Result (Result (..))
import Schema (FieldSchema (..), Schema (..))
import System.Environment qualified as GhcEnvironment
import Task (Task)
import Task qualified
import Text (Text, fromLinkedList, toLinkedList)
import Text qualified
import ToText (ToText)
import Unknown qualified
import Version qualified


newtype OptionsParser value = OptionsParser (OptEnvConf.Parser value)
  deriving (Functor, Applicative)


map :: (a -> b) -> OptionsParser a -> OptionsParser b
map f (OptionsParser parser) = OptionsParser (Mappable.fmap f parser)


instance (Unknown.Convertible value) => Show (OptionsParser value) where
  show _ = do
    let typeName = Unknown.getTypeName @value
    "[OptionsParser " ++ Text.toLinkedList typeName ++ "]"


data CommandOptions value = CommandOptions
  { name :: Text,
    description :: Text,
    version :: Maybe Version,
    decoder :: OptionsParser value
  }
  deriving (Show)


newtype Error = Error Text
  deriving (Show)


parseHandler :: CommandOptions event -> Task _ event
parseHandler options = do
  rawArgs <- Task.fromIO GhcEnvironment.getArgs
  parseArguments options rawArgs


-- | Print standalone root help or a configured version and return 'Nothing'.
-- All other invocations, including no arguments, use the command decoder.
parseRoot :: CommandOptions event -> Task Error (Maybe event)
parseRoot options = do
  rawArgs <- Task.fromIO GhcEnvironment.getArgs
  let display message = do
        Console.print message
        Task.yield Nothing
  case (rawArgs, options.version) of
    (["--help"], _) -> display (rootHelp options)
    (["-h"], _) -> display (rootHelp options)
    (["--version"], Just version) -> do
      let program = options.name
      display [fmt|#{program} #{Version.toText version}|]
    _ -> parseArguments options rawArgs |> Task.map Just


rootHelp :: CommandOptions event -> Text
rootHelp options = do
  let flags = case options.version of
        Just _ -> "--help | -h | --version" :: Text
        Nothing -> "--help | -h"
  let (OptionsParser parser) = options.decoder
  let docs = Docs.parserOptDocs parser
  let render chunks = chunks |> GhcColour.renderChunksText GhcColour.WithoutColours |> Text.trimRight
  let details = docs |> Docs.renderLongOptDocs |> render
  let program = options.name
  let usage = [fmt|Usage: #{program} (#{flags})|]
  let commandUsage = if Text.isEmpty details
        then ""
        else do
          let synopsis = docs |> Docs.renderShortOptDocs (Text.toLinkedList program) |> render
          [fmt|       #{synopsis}|]
  [usage, commandUsage, options.description, details]
    |> Array.dropIf Text.isEmpty
    |> Text.joinWith "\n"


parseArguments :: CommandOptions event -> [LinkedList Char] -> Task Error event
parseArguments options rawArgs = do
  let (OptionsParser parser) = options.decoder
  rawEnv <- Task.fromIO GhcEnvironment.getEnvironment
  let args = Args.parseArgs rawArgs
  let envMap = EnvMap.parse rawEnv
  parseResult <- Task.fromIO (OptEnvConf.runParserOn Nothing parser args envMap Nothing)
  case parseResult of
    GhcEither.Right result -> Task.yield result
    GhcEither.Left errs -> do
        let errorChunks = GhcOptError.renderErrors errs
        let errorText = GhcColour.renderChunksText GhcColour.WithoutColours errorChunks
        Task.throw (Error [fmt|Failed to parse CLI arguments:\n#{errorText}|])


data TextConfig = TextConfig
  { help :: Text,
    long :: Text,
    short :: Char,
    metavar :: Text,
    value :: Maybe Text
  }


defaultTextConfig :: TextConfig
defaultTextConfig =
  TextConfig
    { help = defaultValue,
      long = defaultValue,
      short = defaultValue,
      metavar = defaultValue,
      value = Nothing
    }


instance Default TextConfig where
  def = defaultTextConfig


text :: TextConfig -> OptionsParser Text
text config = do
  let defaultValueMods = case config.value of
        Just val -> [OptEnvConf.value val]
        Nothing -> []
  let mods =
        [ OptEnvConf.help (config.help |> Text.toLinkedList),
          OptEnvConf.long (config.long |> Text.toLinkedList),
          OptEnvConf.short config.short,
          OptEnvConf.metavar (config.metavar |> Text.toLinkedList),
          OptEnvConf.option,
          OptEnvConf.reader OptEnvConf.str
        ]
          ++ defaultValueMods
  OptionsParser (OptEnvConf.setting mods)


data PathConfig = PathConfig
  { help :: Text,
    long :: Text,
    short :: Char,
    metavar :: Text,
    value :: Maybe Path
  }


defaultPathConfig :: PathConfig
defaultPathConfig =
  PathConfig
    { help = defaultValue,
      long = defaultValue,
      short = defaultValue,
      metavar = defaultValue,
      value = Nothing
    }


instance Default PathConfig where
  def = defaultPathConfig


path :: PathConfig -> OptionsParser Path
path config = do
  let defaultValueMods = case config.value of
        Just val -> [OptEnvConf.value val]
        Nothing -> []
  let mods =
        [ OptEnvConf.help (config.help |> Text.toLinkedList),
          OptEnvConf.long (config.long |> Text.toLinkedList),
          OptEnvConf.short config.short,
          OptEnvConf.metavar (config.metavar |> Text.toLinkedList),
          OptEnvConf.option,
          OptEnvConf.reader OptEnvConf.str
        ]
          ++ defaultValueMods
  OptionsParser (OptEnvConf.setting mods)


data JsonConfig value = JsonConfig
  { help :: Text,
    long :: Text,
    short :: Char,
    metavar :: Text,
    value :: Maybe value
  }


defaultJsonConfig :: (Default value) => (JsonConfig value)
defaultJsonConfig =
  JsonConfig
    { help = defaultValue,
      long = defaultValue,
      short = defaultValue,
      metavar = defaultValue,
      value = Nothing
    }


instance (Default value) => Default (JsonConfig value) where
  def = defaultJsonConfig


json ::
  ( Default value,
    ToText value,
    Eq value,
    Aeson.FromJSON value
  ) =>
  JsonConfig value ->
  OptionsParser value
json config = do
  let parseFunction textToParse = do
        let either = Aeson.eitherDecodeStrict (Text.convert textToParse)
        case either of
          GhcEither.Left err -> Err (Text.fromLinkedList err)
          GhcEither.Right val -> Ok val
  parseWith (parseFunction) config


data FlagConfig = FlagConfig
  { help :: Text,
    long :: Text,
    short :: Char,
    value :: Maybe Bool
  }


defaultFlagConfig :: FlagConfig
defaultFlagConfig =
  FlagConfig
    { help = defaultValue,
      long = defaultValue,
      short = defaultValue,
      value = defaultValue
    }


instance Default FlagConfig where
  def = defaultFlagConfig


flag :: FlagConfig -> OptionsParser Bool
flag config = do
  let mods =
        [ OptEnvConf.help (config.help |> Text.toLinkedList),
          OptEnvConf.long (config.long |> Text.toLinkedList),
          OptEnvConf.short config.short,
          OptEnvConf.switch True,
          OptEnvConf.value False
        ]
  OptionsParser (OptEnvConf.setting mods)


parseWith ::
  (ToText value) =>
  (Text -> Result Text value) ->
  JsonConfig value ->
  OptionsParser value
parseWith parseFunc config = do
  let mods =
        [ OptEnvConf.help (config.help |> Text.toLinkedList),
          OptEnvConf.long (config.long |> Text.toLinkedList),
          OptEnvConf.short config.short,
          OptEnvConf.metavar (config.metavar |> Text.toLinkedList),
          OptEnvConf.option,
          OptEnvConf.reader OptEnvConf.str
        ]
  let stringParser = OptEnvConf.setting mods :: OptEnvConf.Parser (LinkedList Char)
  let checkedParser =
        OptEnvConf.checkMapEither
          ( \charList -> do
              let textToParse = Text.fromLinkedList charList
              let result = parseFunc textToParse
              resultToEither result
          )
          stringParser
  let finalParser = case config.value of
        Just val -> checkedParser Applicative.<|> Applicative.pure val
        Nothing -> checkedParser
  OptionsParser finalParser


resultToEither :: Result Text value -> Either (LinkedList Char) value
resultToEither (Ok val) = GhcEither.Right val
resultToEither (Err err) = GhcEither.Left (Text.toLinkedList err)


commands :: Array (CommandOptions value) -> OptionsParser value
commands commandConfigs = do
  let cmds =
        commandConfigs
          |> Array.map
            ( \config -> do
                let (OptionsParser handler) = config.decoder
                let name = config.name |> Text.toLinkedList
                let description = config.description |> Text.toLinkedList
                OptEnvConf.command name description handler
            )
          |> Array.toLinkedList
  OptionsParser (OptEnvConf.commands cmds)


-- | Generate a parser from a Schema that produces a JSON Value.
-- This allows schema-driven CLI argument parsing where each field
-- in the schema becomes a CLI option.
fromSchema :: Schema -> OptionsParser Aeson.Value
fromSchema schema =
  case schema of
    SObject fields -> do
      let parsers = fields |> Array.map fromFieldSchema
      let initial = OptionsParser (Applicative.pure [])
      -- NOTE: Array.foldl has non-standard argument order: (element -> accumulator -> accumulator)
      -- instead of the standard (accumulator -> element -> accumulator)
      let combine parser acc = do
            let (OptionsParser accP) = acc
            let (OptionsParser fieldP) = parser
            OptionsParser (Applicative.liftA2 (\pairs pair -> pairs ++ [pair]) accP fieldP)
      let combined = Array.foldl combine initial parsers
      map
        ( \pairs -> do
            let jsonPairs = Functor.fmap (\(k, v) -> (GhcAesonKey.fromText k, v)) pairs
            Aeson.object jsonPairs
        )
        combined
    SText ->
      map Aeson.String (OptionsParser (OptEnvConf.setting [OptEnvConf.reader OptEnvConf.str, OptEnvConf.argument]))
    SInt ->
      map (\n -> Aeson.toJSON (n :: Int)) (OptionsParser (OptEnvConf.setting [OptEnvConf.reader OptEnvConf.auto, OptEnvConf.argument]))
    SNumber ->
      map (\n -> Aeson.toJSON (n :: Float)) (OptionsParser (OptEnvConf.setting [OptEnvConf.reader OptEnvConf.auto, OptEnvConf.argument]))
    SBool ->
      map Aeson.Bool (OptionsParser (OptEnvConf.setting [OptEnvConf.reader OptEnvConf.auto, OptEnvConf.argument]) :: OptionsParser Bool)
    _ ->
      map Aeson.String (OptionsParser (OptEnvConf.setting [OptEnvConf.reader OptEnvConf.str, OptEnvConf.argument]))


-- | Generate a parser for a single field producing a (fieldName, value) pair.
-- The field name is converted to kebab-case for the CLI long option.
fromFieldSchema :: FieldSchema -> OptionsParser (Text, Aeson.Value)
fromFieldSchema field = do
  let kebabName = field.fieldName |> Text.toKebabCase |> Text.toLinkedList
  let helpText = field.fieldDescription |> Text.toLinkedList
  case field.fieldSchema of
    SText -> do
      let parser = OptEnvConf.setting [OptEnvConf.long kebabName, OptEnvConf.help helpText, OptEnvConf.option, OptEnvConf.reader OptEnvConf.str]
      map (\val -> (field.fieldName, Aeson.String val)) (OptionsParser parser)
    SInt -> do
      let parser = OptEnvConf.setting [OptEnvConf.long kebabName, OptEnvConf.help helpText, OptEnvConf.option, OptEnvConf.reader OptEnvConf.auto] :: OptEnvConf.Parser Int
      map (\n -> (field.fieldName, Aeson.toJSON n)) (OptionsParser parser)
    SNumber -> do
      let parser = OptEnvConf.setting [OptEnvConf.long kebabName, OptEnvConf.help helpText, OptEnvConf.option, OptEnvConf.reader OptEnvConf.auto] :: OptEnvConf.Parser Float
      map (\n -> (field.fieldName, Aeson.toJSON n)) (OptionsParser parser)
    SBool -> do
      let parser = OptEnvConf.setting [OptEnvConf.long kebabName, OptEnvConf.help helpText, OptEnvConf.switch True, OptEnvConf.value False]
      map (\b -> (field.fieldName, Aeson.Bool b)) (OptionsParser parser)
    SOptional innerSchema -> do
      let innerField = FieldSchema {fieldName = field.fieldName, fieldSchema = innerSchema, fieldRequired = False, fieldDescription = field.fieldDescription}
      let (OptionsParser innerParser) = fromFieldSchema innerField
      let optionalParser = Applicative.optional innerParser
      map
        ( \result ->
            case result of
              Just (_, val) -> (field.fieldName, val)
              Nothing -> (field.fieldName, Aeson.Null)
        )
        (OptionsParser optionalParser)
    SEnum variants -> do
      let variantList = variants |> Array.toLinkedList |> LinkedList.map Text.toLinkedList |> LinkedList.intersperse ", " |> LinkedList.concat
      let enumHelp = helpText ++ " (one of: " ++ variantList ++ ")"
      let parser = OptEnvConf.setting [OptEnvConf.long kebabName, OptEnvConf.help enumHelp, OptEnvConf.option, OptEnvConf.reader OptEnvConf.str] :: OptEnvConf.Parser Text
      let checkedParser =
            OptEnvConf.checkMapEither
              ( \val ->
                  case Array.find (\v -> v == val) variants of
                    Just _ -> GhcEither.Right val
                    Nothing -> GhcEither.Left (Text.toLinkedList [fmt|Invalid value: expected one of #{variantList}|])
              )
              parser
      map (\val -> (field.fieldName, Aeson.String val)) (OptionsParser checkedParser)
    SArray innerSchema -> do
      let innerField = FieldSchema {fieldName = field.fieldName, fieldSchema = innerSchema, fieldRequired = field.fieldRequired, fieldDescription = field.fieldDescription}
      let (OptionsParser innerParser) = fromFieldSchema innerField
      let manyParser = map (\pairs -> pairs |> Mappable.fmap (\(_, v) -> v)) (OptionsParser (Applicative.many innerParser))
      map
        ( \vals ->
            (field.fieldName, Aeson.toJSON vals)
        )
        manyParser
    _ -> do
      -- Fallback: parse as JSON string for complex types
      let parser = OptEnvConf.setting [OptEnvConf.long kebabName, OptEnvConf.help helpText, OptEnvConf.option, OptEnvConf.reader OptEnvConf.str] :: OptEnvConf.Parser Text
      map (\val -> (field.fieldName, Aeson.String val)) (OptionsParser parser)
