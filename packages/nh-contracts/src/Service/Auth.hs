-- | Request context for command authentication.
--
-- This module provides the 'RequestContext' type that is passed to all
-- command decide functions, enabling authorization decisions in the domain layer.
--
-- = Design Philosophy
--
-- * **Uniform signature**: ALL commands receive RequestContext, no type-level complexity
-- * **Explicit context**: Type signature shows what's available
-- * **Domain-driven auth**: Commands decide their own authorization logic
--
-- = Usage
--
-- @
-- -- Anonymous-friendly (ignore context)
-- decide :: CreateCart -> Maybe CartEntity -> RequestContext -> Decision CartEvent
-- decide _ entity _ctx = ...
--
-- -- Auth-required
-- decide :: AddItem -> Maybe CartEntity -> RequestContext -> Decision CartEvent
-- decide cmd entity ctx = case ctx.user of
--   Nothing -> Decider.reject "Authentication required"
--   Just user | entity.ownerId /= user.sub -> Decider.reject "Not your cart"
--   Just user -> Decider.acceptExisting [...]
--
-- -- Using file attachments
-- decide :: UploadDocument -> Maybe DocEntity -> RequestContext -> Decision DocEvent
-- decide cmd entity ctx = case Map.get cmd.attachment ctx.files of
--   Nothing -> Decider.reject "Attachment not found or expired"
--   Just file -> Decider.acceptExisting [DocumentUploaded { fileRef = file.ref, ... }]
-- @
module Service.Auth (
  -- * Request Context
  RequestContext (..),
  RequestOrigin (..),

  -- * User Identity (re-exported from Auth.Claims)
  UserClaims (..),

  -- * Building Context
  emptyContext,
  anonymousContext,
  authenticatedContext,
  trustedContext,
  withFiles,
) where

import Auth.Claims (UserClaims (..))
import Basics
import DateTime (DateTime)
import DateTime qualified
import Map (Map)
import Map qualified
import Maybe (Maybe (..))
import Service.FileUpload.Core (FileRef)
import Service.FileUpload.ResolvedFile (ResolvedFile)
import Task (Task)
import Task qualified
import Text (Text)
import Uuid (Uuid)
import Uuid qualified


-- | Origin metadata from a Web request.
--
-- Both fields are optional because a transport may not receive one or both
-- values. The values are untrusted metadata, not authenticated identity.
data RequestOrigin = RequestOrigin
  { clientAddress :: Maybe Text
  -- ^ Client IP address reported by the Web transport.
  , userAgent :: Maybe Text
  -- ^ User-Agent header reported by the Web transport.
  }
  deriving (Eq, Generic, Show)


-- | Context for command execution.
--
-- Available to ALL decide functions regardless of auth requirements.
-- This provides a uniform interface - commands decide what auth logic they need.
data RequestContext = RequestContext
  { user :: Maybe UserClaims
  -- ^ User identity from validated JWT. Nothing if anonymous/unauthenticated.
  , files :: Map FileRef ResolvedFile
  -- ^ Resolved file references from the command payload.
  -- Commands can look up FileRef values to get file metadata.
  , requestId :: Uuid
  -- ^ Unique identifier for this request (for tracing/logging)
  , timestamp :: DateTime
  -- ^ When the request was received
  , trustedBypass :: Bool
  -- ^ When True, the command executor's 'canExecuteImpl' gate is skipped.
  -- Set by 'trustedContext' for transports that ran without JWT auth
  -- configured ('Application.withAuth' not wired); preserves the
  -- "no-auth deployment" semantics where every command was reachable
  -- regardless of its 'canAccess' declaration. False on every other
  -- constructor.
  , origin :: Maybe RequestOrigin
  -- ^ HTTP request origin when a Web command supplies it. Internal contexts
  -- have no request origin.
  }
  deriving (Generic, Show)


-- | Create an empty context for testing or internal use.
-- Uses a nil UUID and Unix epoch timestamp.
emptyContext :: RequestContext
emptyContext =
  RequestContext
    { user = Nothing
    , files = Map.empty
    , requestId = Uuid.nil
    , timestamp = DateTime.fromEpochSeconds 0
    , trustedBypass = False
    , origin = Nothing
    }


-- | Create an anonymous context with generated request ID and current timestamp.
anonymousContext :: Task err RequestContext
anonymousContext = do
  reqId <- Uuid.generate
  now <- DateTime.now
  Task.yield
    RequestContext
      { user = Nothing
      , files = Map.empty
      , requestId = reqId
      , timestamp = now
      , trustedBypass = False
      , origin = Nothing
      }


-- | Create an authenticated context with the given user claims.
authenticatedContext :: UserClaims -> Task err RequestContext
authenticatedContext claims = do
  reqId <- Uuid.generate
  now <- DateTime.now
  Task.yield
    RequestContext
      { user = Just claims
      , files = Map.empty
      , requestId = reqId
      , timestamp = now
      , trustedBypass = False
      , origin = Nothing
      }


-- | Create a context for "no JWT auth configured" deployments.
--
-- The command executor's 'canExecuteImpl' gate is skipped when this
-- context is supplied, so every command remains reachable regardless of
-- its 'canAccess' declaration. Only the Web transport should construct
-- this — and only when 'authEnabled = Nothing' (i.e. the application
-- never wired 'Application.withAuth').
--
-- Tests that exercise the gate should use 'anonymousContext' or
-- 'authenticatedContext'; 'trustedContext' is reserved for the
-- transport-level configuration switch.
trustedContext :: Task err RequestContext
trustedContext = do
  reqId <- Uuid.generate
  now <- DateTime.now
  Task.yield
    RequestContext
      { user = Nothing
      , files = Map.empty
      , requestId = reqId
      , timestamp = now
      , trustedBypass = True
      , origin = Nothing
      }


-- | Add resolved files to a request context.
-- Used by the command execution pipeline after resolving FileRefs.
withFiles :: Map FileRef ResolvedFile -> RequestContext -> RequestContext
withFiles resolvedFiles ctx =
  ctx { files = resolvedFiles }
