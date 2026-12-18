{-# LANGUAGE OverloadedStrings #-}

-- | OpenAPI 3.0 spec generation from NeoHaskell Schema types.
--
-- This module converts library-agnostic Schema representations to OpenAPI
-- specifications using the openapi3 package.
--
-- Usage:
--
-- @
-- import Schema qualified
-- import Schema.OpenApi qualified as OpenApi
--
-- -- Convert a Schema to OpenAPI Schema
-- let schema = Schema.SObject [...]
-- let openApiSchema = OpenApi.toOpenApiSchema schema
--
-- -- Generate full OpenAPI spec
-- let apiInfo = ApiInfo "My API" "1.0.0" "API description"
-- let spec = OpenApi.toOpenApiSpec apiInfo cmdSchemas querySchemas
-- @
module Schema.OpenApi (
  toOpenApiSchema,
  EndpointSchemas (..),
  toOpenApiSpec,
  toOpenApiSpecWithQueryById,
) where

import Array qualified
import Basics
import Data.Monoid qualified as GhcMonoid
import Data.OpenApi (OpenApi)
import Data.OpenApi qualified as OpenApi
import Data.OpenApi.Lens qualified as OpenApiLens
import Control.Lens qualified as Lens
import Data.Aeson qualified as Aeson
import Data.HashMap.Strict.InsOrd qualified as InsOrdHashMap
import Data.HashSet.InsOrd qualified as InsOrdHashSet
import LinkedList qualified
import Map (Map)
import Map qualified
import Maybe (Maybe (..))
import Maybe qualified
import Schema (FieldSchema (..), Schema (..))
import Service.Application.Types (ApiInfo (..))
import Service.Transport (EndpointSchema (..))
import Set qualified
import Text (Text)
import Text qualified


-- | Convert NeoHaskell Schema to OpenAPI Schema.
--
-- This handles all Schema constructors and produces a corresponding
-- OpenAPI schema representation.
toOpenApiSchema :: Schema -> OpenApi.Schema
toOpenApiSchema schema = case schema of
  SNull -> do
    GhcMonoid.mempty
      |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiNull)
  
  SBool -> do
    GhcMonoid.mempty
      |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiBoolean)
  
  SInt -> do
    GhcMonoid.mempty
      |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiInteger)
  
  SNumber -> do
    GhcMonoid.mempty
      |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiNumber)
  
  SText -> do
    GhcMonoid.mempty
      |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiString)
  
  SArray itemSchema -> do
    let itemsSchema = toOpenApiSchema itemSchema
    GhcMonoid.mempty
      |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiArray)
      |> Lens.set OpenApiLens.items (Just (OpenApi.OpenApiItemsObject (OpenApi.Inline itemsSchema)))
  
  SOptional innerSchema -> do
    toOpenApiSchema innerSchema
      |> Lens.set OpenApiLens.nullable (Just True)
  
  SObject fields -> do
    let properties = fields
          |> Array.map (\field -> (field.fieldName, OpenApi.Inline (toOpenApiSchema field.fieldSchema)))
          |> Array.toLinkedList
          |> InsOrdHashMap.fromList
    let required = fields
          |> Array.takeIf (\field -> field.fieldRequired)
          |> Array.map (\field -> field.fieldName)
          |> Array.toLinkedList
    GhcMonoid.mempty
      |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiObject)
      |> Lens.set OpenApiLens.properties properties
      |> Lens.set OpenApiLens.required required
  
  SEnum variants -> do
    let enumValues = variants
          |> Array.toLinkedList
    GhcMonoid.mempty
      |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiString)
      |> Lens.set OpenApiLens.enum_ (Just (enumValues |> LinkedList.map (\t -> Aeson.toJSON t)))
  
  SUnion variants -> do
    let variantSchemas = variants
          |> Array.map (\(name, contentsSchema) -> do
               let tagSchema = GhcMonoid.mempty
                     |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiString)
                     |> Lens.set OpenApiLens.enum_ (Just [Aeson.toJSON name])
               let wrappedContents =
                     ( Array.fromLinkedList [("contents", OpenApi.Inline (toOpenApiSchema contentsSchema))]
                     , Array.fromLinkedList ["contents"]
                     )
               let (contentsProperties, contentsRequired) = case contentsSchema of
                     SObject fields -> do
                       if Array.any (\field -> Text.isEmpty field.fieldName) fields
                         then wrappedContents
                         else do
                           let fieldProperties = fields
                                 |> Array.map (\field -> (field.fieldName, OpenApi.Inline (toOpenApiSchema field.fieldSchema)))
                           let fieldRequired = fields
                                 |> Array.takeIf (\field -> field.fieldRequired)
                                 |> Array.map (\field -> field.fieldName)
                           (fieldProperties, fieldRequired)
                     _ -> wrappedContents
               let properties = contentsProperties
                     |> Array.prepend (Array.fromLinkedList [("tag", OpenApi.Inline tagSchema)])
                     |> Array.toLinkedList
                     |> InsOrdHashMap.fromList
               let required = contentsRequired
                     |> Array.takeIf (\fieldName -> fieldName != "tag")
                     |> Array.prepend (Array.fromLinkedList ["tag"])
                     |> Array.toLinkedList
               GhcMonoid.mempty
                 |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiObject)
                 |> Lens.set OpenApiLens.title (Just name)
                 |> Lens.set OpenApiLens.properties properties
                 |> Lens.set OpenApiLens.required required)
          |> Array.toLinkedList
    GhcMonoid.mempty
      |> Lens.set OpenApiLens.oneOf (Just (variantSchemas |> LinkedList.map OpenApi.Inline))

  SUnionWithContents variants ->
    toOpenApiSchema
      (SUnion (variants |> Array.map (\(name, contentsSchema) ->
        (name, SObject [FieldSchema "contents" contentsSchema True ""]))))
  
  SRef refName -> do
    -- Note: Schema references in OpenAPI are handled at the usage site via Referenced type,
    -- not as a field on Schema itself. We encode the reference as the schema title.
    GhcMonoid.mempty
      |> Lens.set OpenApiLens.title (Just refName)
      |> Lens.set OpenApiLens.description (Just [fmt|Reference to: {refName}|])


-- | The endpoint schema groups included in an OpenAPI specification.
--
-- Query-by-ID schemas produce UUID-keyed query paths. OAuth2 and file schemas
-- describe the built-in routes when those features are enabled.
data EndpointSchemas = EndpointSchemas
  { commandSchemas :: Map Text EndpointSchema
  , querySchemas :: Map Text EndpointSchema
  , queryByIdSchemas :: Map Text EndpointSchema
  , oauth2Schemas :: Map Text EndpointSchema
  , fileSchemas :: Map Text EndpointSchema
  }


-- | Generate OpenAPI 3.0 specification from endpoint schemas.
--
-- Creates a complete OpenAPI spec with:
-- - Info section (title, version, description)
-- - Tags for grouping endpoints (entity names for commands, "Queries" for queries,
--   "Authentication" for OAuth2, "Files" for file upload)
-- - Paths for all endpoint types
-- - Request/response schemas
-- - Standard HTTP status codes
--
-- This five-argument function remains available for callers without
-- query-by-ID schemas.
toOpenApiSpec ::
  ApiInfo ->
  Map Text EndpointSchema ->  -- ^ Command schemas (tagged by entity name)
  Map Text EndpointSchema ->  -- ^ Query schemas (tagged "Queries")
  Map Text EndpointSchema ->  -- ^ OAuth2 schemas (tagged "Authentication")
  Map Text EndpointSchema ->  -- ^ File upload schemas (tagged "Files")
  OpenApi
toOpenApiSpec apiInfo commandSchemas querySchemas oauth2Schemas fileSchemas =
  toOpenApiSpecWithQueryById apiInfo
    EndpointSchemas
      { commandSchemas = commandSchemas
      , querySchemas = querySchemas
      , queryByIdSchemas = Map.empty
      , oauth2Schemas = oauth2Schemas
      , fileSchemas = fileSchemas
      }


-- | Generate an OpenAPI spec with collection and UUID-keyed query operations.
--
-- The legacy 'toOpenApiSpec' API omits the query-by-ID schema family.
toOpenApiSpecWithQueryById ::
  ApiInfo ->
  EndpointSchemas ->
  OpenApi
toOpenApiSpecWithQueryById apiInfo endpointSchemas = do
  let commandSchemas = endpointSchemas.commandSchemas
  let querySchemas = endpointSchemas.querySchemas
  let queryByIdSchemas = endpointSchemas.queryByIdSchemas
  let oauth2Schemas = endpointSchemas.oauth2Schemas
  let fileSchemas = endpointSchemas.fileSchemas
  let info = GhcMonoid.mempty
        |> Lens.set OpenApiLens.title apiInfo.apiTitle
        |> Lens.set OpenApiLens.version apiInfo.apiVersion
        |> Lens.set OpenApiLens.description (Just apiInfo.apiDescription)

  -- Collect unique entity names from commands for tags
  let commandEntityNames = commandSchemas
        |> Map.values
        |> Array.foldl (\schema acc ->
             case schema.entityName of
               Just name -> Set.insert name acc
               Nothing -> acc
           ) Set.empty

  -- Build list of all tag names
  let hasQueries = Map.length querySchemas > 0 || Map.length queryByIdSchemas > 0
  let hasOAuth2 = Map.length oauth2Schemas > 0
  let hasFiles = Map.length fileSchemas > 0

  let allTagNames = commandEntityNames
        |> Set.toArray
        |> (\names -> if hasQueries then Array.pushBack (Text.fromLinkedList "Queries") names else names)
        |> (\names -> if hasOAuth2 then Array.pushBack (Text.fromLinkedList "Authentication") names else names)
        |> (\names -> if hasFiles then Array.pushBack (Text.fromLinkedList "Files") names else names)

  -- Generate OpenAPI tag definitions
  let tags = allTagNames
        |> Array.map (\tagName -> OpenApi.Tag
             { OpenApi._tagName = tagName
             , OpenApi._tagDescription = Just [fmt|#{tagName} endpoints|]
             , OpenApi._tagExternalDocs = Nothing
             })
        |> Array.toLinkedList
        |> InsOrdHashSet.fromList

  -- Generate paths for each endpoint type
  let commandPaths = commandSchemas
        |> Map.entries
        |> Array.map (\(name, schema) -> makeCommandPath name schema)
        |> Array.map (\(path, item) -> (Text.toLinkedList path, item))
        |> Array.toLinkedList
        |> InsOrdHashMap.fromList

  let queryPaths = querySchemas
        |> Map.entries
        |> Array.map (\(name, schema) -> makeQueryPath name schema)
        |> Array.map (\(path, item) -> (Text.toLinkedList path, item))
        |> Array.toLinkedList
        |> InsOrdHashMap.fromList

  let queryByIdPaths = queryByIdSchemas
        |> Map.entries
        |> Array.map (\(name, schema) -> makeQueryByIdPath name schema)
        |> Array.map (\(path, item) -> (Text.toLinkedList path, item))
        |> Array.toLinkedList
        |> InsOrdHashMap.fromList

  let oauth2Paths = oauth2Schemas
        |> Map.entries
        |> Array.map (\(name, schema) -> makeOAuth2Path name schema)
        |> Array.map (\(path, item) -> (Text.toLinkedList path, item))
        |> Array.toLinkedList
        |> InsOrdHashMap.fromList

  let filePaths = fileSchemas
        |> Map.entries
        |> Array.map (\(name, schema) -> makeFilePath name schema)
        |> Array.map (\(path, item) -> (Text.toLinkedList path, item))
        |> Array.toLinkedList
        |> InsOrdHashMap.fromList

  let allPaths = commandPaths
        |> InsOrdHashMap.union queryPaths
        |> InsOrdHashMap.union queryByIdPaths
        |> InsOrdHashMap.union oauth2Paths
        |> InsOrdHashMap.union filePaths

  GhcMonoid.mempty
    |> Lens.set OpenApiLens.info info
    |> Lens.set OpenApiLens.tags tags
    |> Lens.set OpenApiLens.paths allPaths


-- | Create OpenAPI path item for a command endpoint.
--
-- Commands use POST /commands/{name} with a request body.
makeCommandPath :: Text -> EndpointSchema -> (Text, OpenApi.PathItem)
makeCommandPath name schema = do
  let kebabName = name |> Text.toKebabCase
  let path = [fmt|/commands/#{kebabName}|]
  let requestBody = case schema.requestSchema of
        Nothing -> Nothing
        Just reqSchema ->
          Just (OpenApi.Inline (GhcMonoid.mempty
            |> Lens.set OpenApiLens.required (Just True)
            |> Lens.set OpenApiLens.content (InsOrdHashMap.fromList
                  [ ("application/json", GhcMonoid.mempty
                      |> Lens.set OpenApiLens.schema (Just (OpenApi.Inline (toOpenApiSchema reqSchema)))
                    )
                  ])
          ))
  
  let responseContent = InsOrdHashMap.fromList
        [ ("application/json", GhcMonoid.mempty
            |> Lens.set OpenApiLens.schema (Just (OpenApi.Inline (toOpenApiSchema schema.responseSchema)))
          )
        ]
  
  let responses = OpenApi.Responses
        { OpenApi._responsesDefault = Nothing
        , OpenApi._responsesResponses = InsOrdHashMap.fromList
            [ (200, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Success"
                |> Lens.set OpenApiLens.content responseContent
              ))
            , (400, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Bad Request"
              ))
            , (401, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Unauthorized"
              ))
            , (403, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Forbidden"
              ))
            , (500, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Internal Server Error"
              ))
            ]
        }
  
  -- Assign tag from entity name (or "API" as fallback)
  let tag = schema.entityName |> Maybe.withDefault "API"

  let operation = GhcMonoid.mempty
        |> Lens.set OpenApiLens.summary (Just name)
        |> Lens.set OpenApiLens.description (Just schema.description)
        |> Lens.set OpenApiLens.deprecated (Just schema.deprecated)
        |> Lens.set OpenApiLens.tags [tag]
        |> Lens.set OpenApiLens.requestBody requestBody
        |> Lens.set OpenApiLens.responses responses

  let pathItem = GhcMonoid.mempty
        |> Lens.set OpenApiLens.post (Just operation)

  (path, pathItem)


makeQueryByIdPath :: Text -> EndpointSchema -> (Text, OpenApi.PathItem)
makeQueryByIdPath name schema = do
  let kebabName = name |> Text.toKebabCase
  let path = [fmt|/queries/#{kebabName}/{id}|]
  let idParameter = GhcMonoid.mempty
        |> Lens.set OpenApiLens.name "id"
        |> Lens.set OpenApiLens.in_ OpenApi.ParamPath
        |> Lens.set OpenApiLens.required (Just True)
        |> Lens.set OpenApiLens.description (Just "Query object UUID")
        |> Lens.set OpenApiLens.schema (Just (OpenApi.Inline (GhcMonoid.mempty
             |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiString)
             |> Lens.set OpenApiLens.format (Just "uuid")
           )))

  let responseContent = InsOrdHashMap.fromList
        [ ("application/json", GhcMonoid.mempty
            |> Lens.set OpenApiLens.schema (Just (OpenApi.Inline (toOpenApiSchema schema.responseSchema)))
          )
        ]
  let responses = OpenApi.Responses
        { OpenApi._responsesDefault = Nothing
        , OpenApi._responsesResponses = InsOrdHashMap.fromList
            [ (200, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Success"
                |> Lens.set OpenApiLens.content responseContent
              ))
            , (400, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Invalid query object UUID"
              ))
            , (401, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Unauthorized"
              ))
            , (403, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Forbidden"
              ))
            , (404, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Query object not found or not visible"
              ))
            , (500, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Internal Server Error"
              ))
            ]
        }

  let operation = GhcMonoid.mempty
        |> Lens.set OpenApiLens.summary (Just name)
        |> Lens.set OpenApiLens.description (Just schema.description)
        |> Lens.set OpenApiLens.deprecated (Just schema.deprecated)
        |> Lens.set OpenApiLens.tags ["Queries"]
        |> Lens.set OpenApiLens.parameters [OpenApi.Inline idParameter]
        |> Lens.set OpenApiLens.responses responses
  let pathItem = GhcMonoid.mempty
        |> Lens.set OpenApiLens.get (Just operation)

  (path, pathItem)


-- | Create OpenAPI path item for a query endpoint.
--
-- Queries use GET /queries/{name} with pagination and NeoQL filtering.
-- The response is a paginated envelope matching 'QueryPageResponse':
-- @{ items: [...], total: Int, hasMore: Bool, effectiveLimit: Int }@
makeQueryPath :: Text -> EndpointSchema -> (Text, OpenApi.PathItem)
makeQueryPath name schema = do
  let kebabName = name |> Text.toKebabCase
  let path = [fmt|/queries/#{kebabName}|]

  let responseContent = InsOrdHashMap.fromList
        [ ("application/json", GhcMonoid.mempty
            |> Lens.set OpenApiLens.schema (Just (OpenApi.Inline (toOpenApiSchema schema.responseSchema)))
          )
        ]

  let responses = OpenApi.Responses
        { OpenApi._responsesDefault = Nothing
        , OpenApi._responsesResponses = InsOrdHashMap.fromList
            [ (200, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Success"
                |> Lens.set OpenApiLens.content responseContent
              ))
            , (401, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Unauthorized"
              ))
            , (403, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Forbidden"
              ))
            , (500, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Internal Server Error"
              ))
            ]
        }

  -- Query parameters for pagination and NeoQL filtering
  let limitParam = GhcMonoid.mempty
        |> Lens.set OpenApiLens.name "limit"
        |> Lens.set OpenApiLens.in_ OpenApi.ParamQuery
        |> Lens.set OpenApiLens.required (Just False)
        |> Lens.set OpenApiLens.description (Just "Max items per page (default: 100, max: 1000)")
        |> Lens.set OpenApiLens.schema (Just (OpenApi.Inline (GhcMonoid.mempty
             |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiInteger)
           )))
  let offsetParam = GhcMonoid.mempty
        |> Lens.set OpenApiLens.name "offset"
        |> Lens.set OpenApiLens.in_ OpenApi.ParamQuery
        |> Lens.set OpenApiLens.required (Just False)
        |> Lens.set OpenApiLens.description (Just "Starting position (default: 0)")
        |> Lens.set OpenApiLens.schema (Just (OpenApi.Inline (GhcMonoid.mempty
             |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiInteger)
           )))
  let qParam = GhcMonoid.mempty
        |> Lens.set OpenApiLens.name "q"
        |> Lens.set OpenApiLens.in_ OpenApi.ParamQuery
        |> Lens.set OpenApiLens.required (Just False)
        |> Lens.set OpenApiLens.description (Just "NeoQL filter expression")
        |> Lens.set OpenApiLens.schema (Just (OpenApi.Inline (GhcMonoid.mempty
             |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiString)
           )))

  -- All queries use the fixed "Queries" tag
  let operation = GhcMonoid.mempty
        |> Lens.set OpenApiLens.summary (Just name)
        |> Lens.set OpenApiLens.description (Just schema.description)
        |> Lens.set OpenApiLens.deprecated (Just schema.deprecated)
        |> Lens.set OpenApiLens.tags ["Queries"]
        |> Lens.set OpenApiLens.parameters [OpenApi.Inline limitParam, OpenApi.Inline offsetParam, OpenApi.Inline qParam]
        |> Lens.set OpenApiLens.responses responses

  let pathItem = GhcMonoid.mempty
        |> Lens.set OpenApiLens.get (Just operation)

  (path, pathItem)


-- | Create OpenAPI path item for an OAuth2 endpoint.
--
-- OAuth2 endpoints use path parameters for provider name:
-- - GET /connect/{provider}
-- - GET /callback/{provider}
-- - DELETE /disconnect/{provider}
makeOAuth2Path :: Text -> EndpointSchema -> (Text, OpenApi.PathItem)
makeOAuth2Path name schema = do
  let path = case name of
        "connect" -> "/connect/{provider}"
        "callback" -> "/callback/{provider}"
        "disconnect" -> "/disconnect/{provider}"
        _ -> [fmt|/oauth2/#{name}|]

  let providerParam = GhcMonoid.mempty
        |> Lens.set OpenApiLens.name "provider"
        |> Lens.set OpenApiLens.in_ OpenApi.ParamPath
        |> Lens.set OpenApiLens.required (Just True)
        |> Lens.set OpenApiLens.schema (Just (OpenApi.Inline (GhcMonoid.mempty
             |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiString)
             |> Lens.set OpenApiLens.description (Just "OAuth2 provider identifier (e.g., google, github)")
           )))

  let responses = OpenApi.Responses
        { OpenApi._responsesDefault = Nothing
        , OpenApi._responsesResponses = InsOrdHashMap.fromList
            [ (302, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Redirect to OAuth2 provider or callback URL"
              ))
            , (400, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Bad Request"
              ))
            , (401, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Unauthorized"
              ))
            , (500, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Internal Server Error"
              ))
            ]
        }

  let operation = GhcMonoid.mempty
        |> Lens.set OpenApiLens.summary (Just [fmt|OAuth2 #{name}|])
        |> Lens.set OpenApiLens.description (Just schema.description)
        |> Lens.set OpenApiLens.deprecated (Just schema.deprecated)
        |> Lens.set OpenApiLens.tags ["Authentication"]
        |> Lens.set OpenApiLens.parameters [OpenApi.Inline providerParam]
        |> Lens.set OpenApiLens.responses responses

  let pathItem = case name of
        "disconnect" -> GhcMonoid.mempty |> Lens.set OpenApiLens.delete (Just operation)
        _ -> GhcMonoid.mempty |> Lens.set OpenApiLens.get (Just operation)

  (path, pathItem)


-- | Create OpenAPI path item for a file endpoint.
--
-- File endpoints:
-- - POST /files/upload (multipart/form-data)
-- - GET /files/{fileRef}
makeFilePath :: Text -> EndpointSchema -> (Text, OpenApi.PathItem)
makeFilePath name schema = do
  case name of
    "upload" -> makeFileUploadPath schema
    "download" -> makeFileDownloadPath schema
    _ -> ([fmt|/files/#{name}|], GhcMonoid.mempty)


-- | Create path item for POST /files/upload
makeFileUploadPath :: EndpointSchema -> (Text, OpenApi.PathItem)
makeFileUploadPath schema = do
  let path = "/files/upload"

  let requestBody = Just (OpenApi.Inline (GhcMonoid.mempty
        |> Lens.set OpenApiLens.required (Just True)
        |> Lens.set OpenApiLens.content (InsOrdHashMap.fromList
              [ ("multipart/form-data", GhcMonoid.mempty
                  |> Lens.set OpenApiLens.schema (Just (OpenApi.Inline (GhcMonoid.mempty
                       |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiObject)
                       |> Lens.set OpenApiLens.properties (InsOrdHashMap.fromList
                            [ ("file", OpenApi.Inline (GhcMonoid.mempty
                                |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiString)
                                |> Lens.set OpenApiLens.format (Just "binary")
                                |> Lens.set OpenApiLens.description (Just "File to upload")
                              ))
                            ])
                       |> Lens.set OpenApiLens.required ["file"]
                     )))
                )
              ])
        ))

  let responseContent = InsOrdHashMap.fromList
        [ ("application/json", GhcMonoid.mempty
            |> Lens.set OpenApiLens.schema (Just (OpenApi.Inline (toOpenApiSchema schema.responseSchema)))
          )
        ]

  let responses = OpenApi.Responses
        { OpenApi._responsesDefault = Nothing
        , OpenApi._responsesResponses = InsOrdHashMap.fromList
            [ (200, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "File uploaded successfully"
                |> Lens.set OpenApiLens.content responseContent
              ))
            , (400, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Bad Request"
              ))
            , (401, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Unauthorized"
              ))
            , (413, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Payload Too Large"
              ))
            , (500, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Internal Server Error"
              ))
            ]
        }

  let operation = GhcMonoid.mempty
        |> Lens.set OpenApiLens.summary (Just "Upload file")
        |> Lens.set OpenApiLens.description (Just schema.description)
        |> Lens.set OpenApiLens.deprecated (Just schema.deprecated)
        |> Lens.set OpenApiLens.tags ["Files"]
        |> Lens.set OpenApiLens.requestBody requestBody
        |> Lens.set OpenApiLens.responses responses

  let pathItem = GhcMonoid.mempty
        |> Lens.set OpenApiLens.post (Just operation)

  (path, pathItem)


-- | Create path item for GET /files/{fileRef}
makeFileDownloadPath :: EndpointSchema -> (Text, OpenApi.PathItem)
makeFileDownloadPath schema = do
  let path = "/files/{fileRef}"

  let fileRefParam = GhcMonoid.mempty
        |> Lens.set OpenApiLens.name "fileRef"
        |> Lens.set OpenApiLens.in_ OpenApi.ParamPath
        |> Lens.set OpenApiLens.required (Just True)
        |> Lens.set OpenApiLens.schema (Just (OpenApi.Inline (GhcMonoid.mempty
             |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiString)
             |> Lens.set OpenApiLens.description (Just "Unique file reference from upload response")
           )))

  let responses = OpenApi.Responses
        { OpenApi._responsesDefault = Nothing
        , OpenApi._responsesResponses = InsOrdHashMap.fromList
            [ (200, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "File content"
                |> Lens.set OpenApiLens.content (InsOrdHashMap.fromList
                     [ ("application/octet-stream", GhcMonoid.mempty
                         |> Lens.set OpenApiLens.schema (Just (OpenApi.Inline (GhcMonoid.mempty
                              |> Lens.set OpenApiLens.type_ (Just OpenApi.OpenApiString)
                              |> Lens.set OpenApiLens.format (Just "binary")
                            )))
                       )
                     ])
              ))
            , (401, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Unauthorized"
              ))
            , (403, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Forbidden - not file owner"
              ))
            , (404, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "File not found or expired"
              ))
            , (500, OpenApi.Inline (GhcMonoid.mempty
                |> Lens.set OpenApiLens.description "Internal Server Error"
              ))
            ]
        }

  let operation = GhcMonoid.mempty
        |> Lens.set OpenApiLens.summary (Just "Download file")
        |> Lens.set OpenApiLens.description (Just schema.description)
        |> Lens.set OpenApiLens.deprecated (Just schema.deprecated)
        |> Lens.set OpenApiLens.tags ["Files"]
        |> Lens.set OpenApiLens.parameters [OpenApi.Inline fileRefParam]
        |> Lens.set OpenApiLens.responses responses

  let pathItem = GhcMonoid.mempty
        |> Lens.set OpenApiLens.get (Just operation)

  (path, pathItem)
