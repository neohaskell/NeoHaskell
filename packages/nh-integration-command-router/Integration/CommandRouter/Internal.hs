-- The ToAction instance requires KnownSymbol (NameOf command), a type family constraint.
{-# LANGUAGE UndecidableInstances #-}

-- | Internal implementation for Integration.CommandRouter.
--
-- This module contains Nick's code — the 'ToAction' instance,
-- HTTP request construction, and tool-call response parsing.
--
-- __This module is not part of Jess's API.__
module Integration.CommandRouter.Internal
  ( -- * For Testing Only
    parseFirstToolCall
  , validateToolName
  , decodeArguments
  , buildMessages
  , buildRequestBody
  , handleHttpSuccess
  , handleHttpError
  , executeRoute
  , openRouterBaseUrl
  ) where

import Array (Array)
import Array qualified
import Basics
import GHC.TypeLits qualified as TypeLits
import Integration qualified
import Integration.CommandRouter.Types (CommandTool (..), Config (..), Request (..))
import Integration.Http qualified as Http
import Integration.Http.Internal ()              -- ToAction (Http.Request command) instance
import Integration.OpenRouter.Internal (RequestBody (..), buildHeaders)
import Integration.OpenRouter.Message (Message)
import Integration.OpenRouter.Message qualified as Message
import Integration.OpenRouter.Request qualified as OpenRouterRequest
import Integration.OpenRouter.Response (Response)
import Integration.OpenRouter.Response qualified as OpenRouterResponse
import Json qualified
import Maybe (Maybe (..))
import Redacted qualified
import Result (Result (..))
import Service.Command.Core (NameOf)
import Task (Task)
import Task qualified
import Text (Text)
import Text qualified


-- | ToAction instance — enables Integration.outbound on CommandRouter.Request.
instance
  ( Json.ToJSON command
  , Json.FromJSON command
  , TypeLits.KnownSymbol (NameOf command)
  ) =>
  Integration.ToAction (Request command)
  where
  toAction request = Integration.action (\ctx -> executeRoute ctx request)


-- | Base URL for OpenRouter API. Defined once, shared with OpenRouter.Internal.
openRouterBaseUrl :: Text
openRouterBaseUrl = "https://openrouter.ai/api/v1"


-- | Full URL for chat completions endpoint. Derived from base URL — CAF computed once per process.
openRouterChatCompletionsUrl :: Text
openRouterChatCompletionsUrl = Text.append openRouterBaseUrl "/chat/completions"


-- | Build the messages array from config and user prompt.
-- Prepends a system message if config.systemPrompt is Just.
buildMessages ::
  Config ->
  Text ->
  Array Message
buildMessages config prompt = do
  let userMsg = Message.user prompt
  case config.systemPrompt of
    Nothing ->
      Array.fromLinkedList [userMsg]
    Just sysText -> do
      let sysMsg = Message.system sysText
      Array.fromLinkedList [sysMsg, userMsg]


-- | Build the OpenRouter RequestBody including tools and tool_choice.
-- Sets tool_choice = "required" unconditionally.
{-# INLINE buildRequestBody #-}
buildRequestBody ::
  forall command.
  Request command ->
  RequestBody
buildRequestBody request = do
  let messages = buildMessages request.config request.prompt
  let toolDefs = request.tools |> Array.map (\tool -> tool.toolDefinition)
  RequestBody
    { messages = messages
    , model = request.model
    , stream = False
    , temperature = request.config.temperature
    , max_tokens = request.config.maxTokens
    , top_p = Nothing
    , frequency_penalty = Nothing
    , presence_penalty = Nothing
    , tools = Just toolDefs
    , tool_choice = Just "required"
    }


-- | Handle an HTTP response from the OpenRouter API for a command routing request.
-- Parses the response body, extracts the first tool call, validates
-- the tool name, and decodes arguments as the command type.
-- Pure function — returns command directly (Http.Request.onSuccess contract).
handleHttpSuccess ::
  forall command.
  Json.FromJSON command =>
  Request command ->
  Http.Response ->
  command
handleHttpSuccess request httpResponse =
  case httpResponse.statusCode of
    code | code >= 200 && code < 300 ->
      case httpResponse.body |> Json.decode of
        Result.Err _ ->
          request.onError "Failed to parse OpenRouter response"
        Result.Ok openRouterResponse ->
          case parseFirstToolCall openRouterResponse of
            Err errText -> request.onError errText
            Ok toolCall ->
              case validateToolName request.tools toolCall of
                Err errText -> request.onError errText
                Ok validToolCall ->
                  case decodeArguments @command validToolCall of
                    Err errText -> request.onError errText
                    Ok cmd -> cmd
    429 ->
      request.onError "OpenRouter rate limit exceeded"
    code | code >= 400 && code < 500 ->
      request.onError [fmt|OpenRouter request error (HTTP #{code})|]
    code ->
      request.onError [fmt|OpenRouter server error (HTTP #{code})|]


-- | Handle an HTTP transport error by delegating to onError.
handleHttpError ::
  forall command.
  Request command ->
  Text ->
  command
handleHttpError request errorText =
  request.onError errorText


-- | Parse the first tool call from an OpenRouter response.
-- Returns Err if choices is empty or the first choice has no tool calls.
parseFirstToolCall ::
  Response ->
  Result Text OpenRouterResponse.ToolCall
parseFirstToolCall response =
  case Array.first response.choices of
    Nothing ->
      Err "No choices in OpenRouter response"
    Just choice ->
      case Array.first choice.toolCalls of
        Nothing ->
          Err "Model did not return a tool call"
        Just toolCall ->
          Ok toolCall


-- | Validate that the AI-returned tool name is in the registered tools list.
-- Defence against prompt injection (F-1 from ADR-0045).
-- Tool name in error messages is truncated to 100 chars.
validateToolName ::
  Array CommandTool ->
  OpenRouterResponse.ToolCall ->
  Result Text OpenRouterResponse.ToolCall
validateToolName tools toolCall = do
  let name = toolCall.function.name
  let truncatedName = name |> Text.left 100
  let isRegistered = tools |> Array.any (\tool -> tool.toolName == name)
  if isRegistered
    then Ok toolCall
    else Err [fmt|Agent returned unregistered tool: #{truncatedName}|]


-- | Decode the tool call arguments as the target command type.
-- Unwraps the Redacted arguments text, then JSON-decodes as command.
-- Tool name in error messages is truncated to 100 chars (F-6 sanitisation).
decodeArguments ::
  forall command.
  Json.FromJSON command =>
  OpenRouterResponse.ToolCall ->
  Result Text command
decodeArguments toolCall = do
  let rawArgs = toolCall.function.arguments |> Redacted.unwrap
  let toolName = toolCall.function.name |> Text.left 100
  case rawArgs |> Json.decodeText of
    Result.Err _ ->
      Err [fmt|Failed to decode tool arguments for #{toolName}|]
    Result.Ok cmd ->
      Ok cmd


-- | Execute the command routing request: build HTTP request, run it,
-- parse tool call response, validate, decode, emit command.
executeRoute ::
  forall command.
  ( Json.ToJSON command
  , Json.FromJSON command
  , TypeLits.KnownSymbol (NameOf command)
  ) =>
  Integration.ActionContext ->
  Request command ->
  Task Integration.IntegrationError (Maybe Integration.CommandPayload)
executeRoute ctx request = do
  if Array.length request.tools == 0
    then do
      let errorCmd = request.onError "CommandRouter.route: tools list is empty"
      let payload = Integration.makeCommandPayload errorCmd
      Task.yield (Just payload)
    else do
      let body = buildRequestBody request
      let openRouterConfig = OpenRouterRequest.Config
            { temperature = request.config.temperature
            , maxTokens = request.config.maxTokens
            , topP = Nothing
            , frequencyPenalty = Nothing
            , presencePenalty = Nothing
            , referer = Nothing
            , title = Nothing
            , timeoutSeconds = request.config.timeoutSeconds
            }
      let headers = buildHeaders openRouterConfig
      let httpRequest = Http.Request
            { method = Http.POST
            , url = openRouterChatCompletionsUrl
            , headers = headers
            , body = Http.json body
            , onSuccess = handleHttpSuccess request
            , onError = Just (handleHttpError request)
            , auth = Http.Bearer "${OPENROUTER_API_KEY}"
            , retry = Http.noRetry
            , timeoutSeconds = request.config.timeoutSeconds
            }
      let httpAction = Integration.toAction httpRequest
      Integration.runAction ctx httpAction
