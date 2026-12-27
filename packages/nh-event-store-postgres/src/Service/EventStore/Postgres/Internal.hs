module Service.EventStore.Postgres.Internal (
  PostgresEventStore (..),
  Ops (..),
  new,
  defaultOps,
  Sessions.Connection (..),
  SubscriptionStore.SubscriptionStore (..),
  withConnection,
  toConnectionSettings,
) where

import Array (Array)
import Array qualified
import Bytes qualified
import AsyncTask qualified
import Basics
import ConcurrentVar (ConcurrentVar)
import ConcurrentVar qualified
import Service.Infra.Postgres.StoreConfig (PostgresEventStore (..))
import Erasable.Internal (NewKey (..))
import Erasable.Internal qualified as ErasableInternal
import Erasable.Cipher qualified as Cipher
import Hasql.Connection qualified as HasqlConnection
import Hasql.Connection.Setting (Setting)
import Hasql.Pool qualified as HasqlPool
import Hasql.Session qualified as HasqlSession
import Json qualified
import Log qualified
import LinkedList (LinkedList)
import Lock qualified
import Map (Map)
import Map qualified
import Maybe (Maybe (..))
import Maybe qualified
import Result (Result (..))
import Service.Infra.Postgres.ConnectionConfig qualified as ConnectionConfig
import Service.Event
import Service.Event.EntityName qualified as EntityName
import Service.Event.EventMetadata (EventMetadata (..))
import Service.Event.EventMetadata qualified as EventMetadata
import Service.Event.StreamId qualified as StreamId
import Service.EventStore.Core
import Service.EventStore.Postgres.Core
import Service.EventStore.Postgres.ErasableKeys qualified as ErasableKeys
import Service.EventStore.Postgres.Notifications qualified as Notifications
import Service.EventStore.Postgres.PostgresEventRecord (PostgresEventRecord (..))
import Service.EventStore.Postgres.Sessions qualified as Sessions
import Service.EventStore.Postgres.SubscriptionStore (SubscriptionStore)
import Service.EventStore.Postgres.SubscriptionStore qualified as SubscriptionStore
import Stream (Stream)
import Stream qualified
import Task (Task)
import Task qualified
import Text (Text)
import Text qualified
import ToText (toText)
import Var (Var)
import Var qualified
import Uuid qualified


instance EventStoreConfig PostgresEventStore where
  createEventStore = new defaultOps


toConnectionSettings :: PostgresEventStore -> Result Text (LinkedList Setting)
toConnectionSettings cfg =
  ConnectionConfig.toConnectionParams
    ConnectionConfig.ConnectionParams
      { host = cfg.host,
        databaseName = cfg.databaseName,
        user = cfg.user,
        password = cfg.password,
        port = cfg.port,
        sslMode = cfg.sslMode,
        sslRootCert = cfg.sslRootCert
      }


-- | Resolve connection settings inside a Task, surfacing a port-validation
-- error (see 'ConnectionConfig.validatePort') as a Text failure. Used by the
-- LISTEN/NOTIFY paths that acquire one-off connections directly.
connectionSettingsOrThrow :: PostgresEventStore -> Task Text (LinkedList Setting)
connectionSettingsOrThrow cfg =
  case toConnectionSettings cfg of
    Ok settings -> Task.yield settings
    Err err -> Task.throw err


data Ops = Ops
  { acquire :: PostgresEventStore -> Task Text Sessions.Connection,
    release :: Sessions.Connection -> Task Text Unit,
    initializeTable :: Sessions.Connection -> Task Text Unit,
    initializeSubscriptions :: Sessions.Connection -> SubscriptionStore -> PostgresEventStore -> Task Text (Task Text Unit)
  }


tableFailure :: HasqlPool.UsageError -> Text
tableFailure failure =
  case failure of
    HasqlPool.ConnectionUsageError detail ->
      Text.joinWith "\n" [connectionFailure detail, "Details: ConnectionUsageError"]
    HasqlPool.AcquisitionTimeoutUsageError ->
      "Timed out waiting for a PostgreSQL connection. Check the pool size and load.\nDetails: AcquisitionTimeoutUsageError"
    HasqlPool.SessionUsageError session -> do
      let reason :: Text
          reason = case session of
            HasqlSession.QueryError _ _ (HasqlSession.ResultError (HasqlSession.ServerError "42501" _ _ _ _)) ->
              "Permission denied. Check the database role's schema and table privileges.\nDetails: SQLSTATE 42501"
            HasqlSession.QueryError _ _ (HasqlSession.ResultError (HasqlSession.ServerError "3F000" _ _ _ _)) ->
              "Check that the schema exists and is on the search path.\nDetails: SQLSTATE 3F000"
            _ -> "Check the database schema and permissions.\nDetails: SessionUsageError"
      [fmt|Could not initialize PostgreSQL event store tables. #{reason}|]


connectionFailure :: HasqlConnection.ConnectionError -> Text
connectionFailure detail = do
  let message = detail |> Maybe.andThen (Bytes.fromLegacy .> Text.fromBytesIfValid) |> Maybe.withDefault ""
  let failedWith :: Text -> Bool
      failedWith reason = message |> Text.lines |> Array.any (Text.endsWith [fmt|failed: #{reason}|])
  let unavailable :: Text -> Text
      unavailable reason =
        Text.joinWith "\n"
          [ [fmt|Could not connect to PostgreSQL. #{reason}|],
            "Check that PostgreSQL is running and verify the host and port. If you use Docker Compose, run docker compose up -d."
          ]
  if message |> Text.contains "password authentication failed"
    then "PostgreSQL authentication failed. Check the database username and password."
    else if message |> Text.contains "FATAL:"
      then "PostgreSQL rejected the connection. Check the database name and access settings."
    else if failedWith "Connection refused"
      then unavailable "Connection refused."
    else if failedWith "No such file or directory" && (message |> Text.startsWith "connection to server on socket")
      then unavailable "The server socket is missing."
    else if failedWith "Connection timed out" || failedWith "timeout expired"
      then unavailable "Connection timed out."
    else "PostgreSQL connection failed. Check the host, port and connection settings."


defaultOps :: Ops
defaultOps = do
  let acquire cfg = do
        let size = cfg.poolSize
        if size <= 0
          then
            Task.throw [fmt|poolSize must be > 0, got #{size}|]
          else
            case toConnectionSettings cfg of
              Err portErr ->
                Task.throw portErr
              Ok settings ->
                settings
                  |> ConnectionConfig.toPoolConfig cfg.poolSize
                  |> HasqlPool.acquire
                  |> Task.fromIO
                  |> Task.map (Sessions.Connection)

  let initializeTable connection = do
        Sessions.createEventsTableSession
          |> Sessions.run connection
          |> Task.mapError tableFailure
        ErasableKeys.createTable
          |> Sessions.run connection
          |> Task.mapError tableFailure

  let initializeSubscriptions _pool subscriptionStore cfg = do
        listenSettings <- connectionSettingsOrThrow cfg
        initialListenConnection <- HasqlConnection.acquire listenSettings |> Task.fromIOEither |> Task.mapError toText
        Task.finally
          (HasqlConnection.release initialListenConnection |> Task.fromIO)
          do
            Sessions.createEventNotificationTriggerFunctionSession
              |> Sessions.runConnection initialListenConnection
              |> Task.mapError toText
            Sessions.createEventNotificationTriggerSession
              |> Sessions.runConnection initialListenConnection
              |> Task.mapError toText
            let connectionFactory = do
                  factorySettings <- connectionSettingsOrThrow cfg
                  listenConnection <- HasqlConnection.acquire factorySettings |> Task.fromIOEither |> Task.mapError toText
                  queryResult <- HasqlConnection.acquire factorySettings |> Task.fromIOEither |> Task.mapError toText |> Task.asResult
                  case queryResult of
                    Ok queryConnection -> Task.yield (listenConnection, queryConnection)
                    Err err -> do
                      HasqlConnection.release listenConnection |> Task.fromIO
                      Task.throw err
            subscriptionStore |> Notifications.connectTo connectionFactory

  let release connection = do
        case connection of
          Sessions.MockConnection ->
            pass
          Sessions.Connection conn ->
            HasqlPool.release conn
              |> Task.fromIO @Unit

  Ops {acquire, initializeTable, initializeSubscriptions, release}


withConnection ::
  PostgresEventStore ->
  (Sessions.Connection -> Task PostgresStoreError result) ->
  Ops ->
  Task PostgresStoreError result
withConnection cfg callback ops = do
  connection <- ops.acquire cfg |> Task.mapError ConnectionAcquisitionError
  result <- callback connection |> Task.asResult
  ops.release connection |> Task.mapError ConnectionReleaseError
  case result of
    Ok res -> Task.yield res
    Err err -> Task.throw err


withConnectionAndError ::
  (Show result) =>
  PostgresEventStore -> (Sessions.Connection -> Task Error result) -> Ops -> Task Error result
withConnectionAndError cfg callback ops = do
  connection <- ops.acquire cfg |> Task.mapError (ConnectionAcquisitionError .> toText .> StorageFailure)
  result <- callback connection |> Task.asResult
  ops.release connection |> Task.mapError (ConnectionReleaseError .> toText .> StorageFailure)
  case result of
    Ok res -> do
      Task.yield res
    Err err ->
      Task.throw err


new ::
  Ops ->
  PostgresEventStore ->
  Task Text (EventStore Json.Value)
new ops cfg = do
  pool <- ops.acquire cfg |> Task.mapError toText
  -- The store owns one pool for its whole lifetime. Sessions.run performs the
  -- per-operation checkout/return through HasqlPool.use; these closures prevent
  -- withConnection from constructing and destroying another pool per call.
  let sharedOps =
        ops
          { acquire = \_ -> Task.yield pool
          , release = \_ -> Task.yield unit
          }
  result <- Task.asResult do
    ops.initializeTable pool |> Task.mapError \message -> do
      let port = cfg.port
      let target :: Text
          target = case cfg.host of
            "localhost" -> [fmt|localhost:#{port}|]
            "127.0.0.1" -> [fmt|127.0.0.1:#{port}|]
            _ -> [fmt|port #{port}|]
      [fmt|#{message} (TableInitializationError, #{target})|]
    insertionLock <- Lock.new
    subscriptionStore <- SubscriptionStore.new |> Task.mapError (toText .> SubscriptionInitializationError .> toText)
    cleanup <- ops.initializeSubscriptions pool subscriptionStore cfg |> Task.mapError (SubscriptionInitializationError .> toText)
    let insertSerially payload = do
          insertResult <- insertImpl sharedOps cfg 0 Array.empty payload |> Task.asResult |> Lock.with insertionLock
          case insertResult of
            Ok success -> Task.yield success
            Err err -> Task.throw err
    let eventStore =
          EventStore
            { insert = insertSerially,
              insertWithErasableKeys = \keys payload -> do
                insertResult <- insertImpl sharedOps cfg 0 keys payload |> Task.asResult |> Lock.with insertionLock
                case insertResult of
                  Ok success -> Task.yield success
                  Err err -> Task.throw err,
              renderProtectedJson = \value ->
                ErasableInternal.renderWith
                  (readKeyState pool)
                  value
                  |> Task.mapError StorageFailure,
              readErasableKey = \reference -> readKeyState pool reference |> Task.mapError StorageFailure,
              eraseErasableKey = \target -> do
                if Text.isEmpty cfg.erasableApplicationScope
                  then Task.throw (StorageFailure "Erasable erasure requires an application scope")
                  else do
                    outcome <- ErasableKeys.eraseScoped cfg.erasableApplicationScope target
                      |> Sessions.run pool
                      |> Task.mapError (toText .> StorageFailure)
                    case outcome of
                      ErasableKeys.ScopeDenied -> Task.throw (StorageFailure "Erasable scope denied")
                      ErasableKeys.CorruptKey -> Task.throw (StorageFailure "Erasable key is corrupt")
                      ErasableKeys.ErasedNow -> Task.yield ErasedNow
                      ErasableKeys.AlreadyErased -> Task.yield AlreadyErased
                      ErasableKeys.UnknownReference -> Task.yield UnknownReference,
              readStreamForwardFrom = readStreamForwardFromImpl sharedOps cfg,
              readStreamBackwardFrom = readStreamBackwardFromImpl sharedOps cfg,
              readAllStreamEvents = readAllStreamEventsImpl sharedOps cfg,
              readAllEventsForwardFrom = readAllEventsForwardFromImpl sharedOps cfg,
              readAllEventsBackwardFrom = readAllEventsBackwardFromImpl sharedOps cfg,
              readAllEventsForwardFromFiltered = readAllEventsForwardFromFilteredImpl sharedOps cfg,
              readAllEventsBackwardFromFiltered = readAllEventsBackwardFromFilteredImpl sharedOps cfg,
              subscribeToAllEvents = subscribeToAllEventsImpl sharedOps cfg subscriptionStore,
              subscribeToAllEventsFromPosition = subscribeToAllEventsFromPositionImpl sharedOps cfg subscriptionStore,
              subscribeToAllEventsFromStart = subscribeToAllEventsFromStartImpl sharedOps cfg subscriptionStore,
              subscribeToEntityEvents = subscribeToEntityEventsImpl sharedOps cfg subscriptionStore,
              subscribeToStreamEvents = subscribeToStreamEventsImpl sharedOps cfg subscriptionStore,
              unsubscribe = unsubscribeImpl subscriptionStore,
              truncateStream = truncateStreamImpl sharedOps cfg,
              close =
                Task.finally
                  (ops.release pool |> Task.mapError toText |> discard)
                  cleanup
            }
    Task.yield eventStore
  case result of
    Ok store -> Task.yield store
    Err err -> do
      ops.release pool |> Task.mapError toText |> discard
      Task.throw err


insertImpl ::
  Ops ->
  PostgresEventStore ->
  Int ->
  Array NewKey ->
  InsertionPayload Json.Value ->
  Task Error InsertionSuccess
insertImpl ops cfg consistencyRetryCount keys payload = do
  res <- insertGo ops cfg keys payload |> Task.asResult
  case res of
    Ok success ->
      Task.yield success
    Err (ConnectionAcquisitionError err) ->
      Task.throw (StorageFailure err)
    Err (ConnectionReleaseError err) ->
      Task.throw (StorageFailure err)
    Err (TableInitializationError err) ->
      Task.throw (StorageFailure err)
    Err (SubscriptionInitializationError err) ->
      Task.throw (StorageFailure err)
    Err (CoreInsertionError err) ->
      Task.throw (InsertionError err)
    Err (SubscriptionStoreError identifier err) ->
      Task.throw (SubscriptionError (SubscriptionId identifier) (toText err))
    Err (SessionError err) -> do
      let isEventsUniqueKeyViolation err =
            (err |> toText |> Text.contains "\"23505\"")
              && (err |> toText |> Text.toLower |> Text.contains "uk_events_stream")
      if (err |> isEventsUniqueKeyViolation) && (payload.insertionType != AnyStreamState)
        then
          Task.throw (InsertionError ConsistencyCheckFailed)
        else
          if (err |> isEventsUniqueKeyViolation) && (payload.insertionType == AnyStreamState) && (consistencyRetryCount < 100)
            then do
              AsyncTask.sleep (consistencyRetryCount + 1)
              insertImpl ops cfg (consistencyRetryCount + 1) keys payload
            else
              Task.throw (InsertionError (InsertionFailed (toText err)))


-- | Whether the stream tail read before the write satisfies the insertion type.
--
-- The write lands at the tail plus one, so UK_Events_Stream rejects any
-- concurrent append that moved the tail after this check. A replay whose
-- events all exist already writes nothing and keeps succeeding, except for
-- 'StreamCreation', which has always required an absent stream.
acceptsStreamTail :: Int -> Maybe (StreamPosition, StreamPosition) -> InsertionType -> Bool
acceptsStreamTail newEventCount latestPositions insertionType = do
  let streamTail = latestPositions |> Maybe.map (\(_, localPosition) -> localPosition)
  let isReplay = newEventCount == 0
  case insertionType of
    AnyStreamState -> True
    StreamCreation -> streamTail == Nothing
    ExistingStream -> isReplay || streamTail != Nothing
    InsertAfter expected -> isReplay || streamTail == Just expected


payloadReferences :: InsertionPayload Json.Value -> Result Text (Array Text)
payloadReferences payload =
  payload.insertions
    |> Array.foldl
      (\insertion accumulated -> do
        before <- accumulated
        next <- ErasableInternal.references insertion.event
        Ok (before |> Array.append next))
      (Ok Array.empty)


readKeyState :: Sessions.Connection -> Text -> Task Text ErasableInternal.KeyState
readKeyState connection reference = do
  stored <- ErasableKeys.readKeyBytes reference |> Sessions.run connection |> Task.mapError toText
  case stored of
    Nothing -> Task.yield ErasableInternal.Missing
    Just Nothing -> Task.yield ErasableInternal.Erased
    Just (Just bytes) ->
      case Cipher.keyFromBytes (Bytes.fromLegacy bytes) of
        Err error -> Task.throw error
        Ok key -> Task.yield (ErasableInternal.Active key)


insertGo ::
  Ops ->
  PostgresEventStore ->
  Array NewKey ->
  InsertionPayload Json.Value ->
  Task PostgresStoreError InsertionSuccess
insertGo ops cfg keys payload =
  ops |> withConnection cfg \conn -> do
    references <-
      case payloadReferences payload of
        Err _ -> Task.throw (CoreInsertionError (InsertionFailed "Malformed erasable envelope"))
        Ok refs -> Task.yield refs
    let protected = not (Array.isEmpty references)
    Task.when ((not protected) && not (Array.isEmpty keys)) do
      Task.throw (CoreInsertionError (InsertionFailed "Erasable key has no event value"))
    keys |> Task.mapArray (\key -> do
      Task.when (not (Array.contains key.reference references)) do
        Task.throw (CoreInsertionError (InsertionFailed "Erasable key has no matching event value")))
      |> discard
    references |> Task.mapArray (\reference -> do
      let supplied = keys |> Array.any (\key -> key.reference == reference)
      Task.unless supplied do
        exists <- ErasableKeys.referenceExists reference |> Sessions.run conn |> Task.mapError SessionError
        Task.when (not exists) do
          Task.throw (CoreInsertionError (InsertionFailed "Erasable reference has no key record")))
      |> discard
    Task.when (payload.insertions |> Array.isEmpty) do
      Task.throw (CoreInsertionError EmptyPayload)

    let payloadEventIds =
          payload.insertions
            |> Array.map (\i -> i.metadata.eventId)

    alreadyExistingIds <-
      Sessions.selectExistingIdsSession payloadEventIds
        |> Sessions.run conn
        |> Task.mapError SessionError

    Task.when (protected && not (Array.isEmpty alreadyExistingIds)) do
      Task.throw (CoreInsertionError ConsistencyCheckFailed)

    Task.when (not (Array.isEmpty alreadyExistingIds)) do
      existingEvents <-
        Sessions.selectExistingEventDataSession alreadyExistingIds
          |> Sessions.run conn
          |> Task.mapError SessionError
      existingEvents |> Task.mapArray (\event -> do
        case ErasableInternal.references event of
          Err _ -> Task.throw (CoreInsertionError (InsertionFailed "Malformed stored erasable envelope"))
          Ok refs -> Task.when (not (Array.isEmpty refs)) do
            Task.throw (CoreInsertionError ConsistencyCheckFailed))
        |> discard

    let insertions =
          payload.insertions
            |> Array.dropIf
              ( \i ->
                  alreadyExistingIds
                    |> Array.contains i.metadata.eventId
              )

    let insertionsCount = insertions |> Array.length

    Task.when (insertionsCount > 100) do
      Task.throw (CoreInsertionError PayloadTooLarge)

    latestPositions <-
      Sessions.selectLatestEventInStream payload.entityName payload.streamId
        |> Sessions.run conn
        |> Task.mapError SessionError

    Task.unless (payload.insertionType |> acceptsStreamTail insertionsCount latestPositions) do
      Task.throw (CoreInsertionError ConsistencyCheckFailed)

    if insertionsCount <= 0
      then do
        let (globalPosition, localPosition) =
              latestPositions |> Maybe.withDefault (StreamPosition 0, StreamPosition 0)
        Task.yield InsertionSuccess {localPosition, globalPosition}
      else do
        resealedInsertions <- insertions |> Task.mapArray (\(insertion :: Insertion Json.Value) -> do
          let insertionId = insertion.metadata.eventId
          event <- ErasableInternal.resealWith
            (\reference ->
              case Array.find (\key -> key.reference == reference) keys of
                Just key -> Task.yield (ErasableInternal.Active key.key)
                Nothing -> do
                  readKeyState conn reference)
            [fmt|event:#{Uuid.toText insertionId}|]
            insertion.event
            |> Task.mapError (InsertionFailed .> CoreInsertionError)
          Task.yield (Insertion {id = insertion.id, event, metadata = insertion.metadata}))
        let offset =
              case payload.insertionType of
                InsertAfter (StreamPosition pos) -> pos + 1
                _ ->
                  latestPositions
                    |> Maybe.map (\(_, StreamPosition localPos) -> localPos + 1)
                    |> Maybe.withDefault 0
        let insertionRecords =
              resealedInsertions |> Array.indexed |> Array.map \(idx, i) -> do
                Sessions.EventInsertionRecord
                  { eventId = i.metadata.eventId,
                    localPosition = offset + fromIntegral idx,
                    globalPosition = Nothing,
                    inlinedStreamId = payload.streamId |> StreamId.toText,
                    entity = payload.entityName |> EntityName.toText,
                    eventData = Json.encode i.event,
                    metadata = Json.encode i.metadata
                  }
        if protected
          then Sessions.insertRecordsWithKeys cfg.erasableApplicationScope keys insertionRecords
            |> Sessions.run conn
            |> Task.mapError SessionError
          else Sessions.insertRecordsIntoStream insertionRecords
            |> Sessions.run conn
            |> Task.mapError SessionError

        case insertionRecords |> Array.last of
          Nothing ->
            "The impossible happened: no insertions were available during insertion"
              |> InsertionFailed
              |> CoreInsertionError
              |> Task.throw
          Just lastInsertion -> do
            lastEventPositions <-
              Sessions.selectInsertedEvent (lastInsertion.eventId)
                |> Sessions.run conn
                |> Task.mapError SessionError

            let (globalPosition, localPosition) =
                  lastEventPositions
                    |> Maybe.withDefault (StreamPosition 0, StreamPosition 0)

            -- Note: Subscribers are notified via PostgreSQL's LISTEN/NOTIFY mechanism
            -- The trigger on the events table sends a NOTIFY to the 'global' channel,
            -- which is handled by Notifications.handler and dispatches to SubscriptionStore

            let insertEntityName = payload.entityName
            let insertStreamId = payload.streamId
            Log.withScope [("component", "EventStore.Postgres")] do
              Log.debug [fmt|Inserted event(s) for #{toText insertEntityName}/#{toText insertStreamId}|]
                |> Task.ignoreError
            Task.yield (InsertionSuccess {localPosition, globalPosition})


readStreamForwardFromImpl ::
  Ops ->
  PostgresEventStore ->
  EntityName ->
  StreamId ->
  StreamPosition ->
  Limit ->
  Task Error (Stream (ReadStreamMessage Json.Value))
readStreamForwardFromImpl ops cfg entityName streamId streamPosition limit = do
  Log.debug [fmt|Reading stream forward: #{toText entityName}/#{toText streamId}|] |> Task.ignoreError
  readingRefs <- newReadingRefs
  stream <- Stream.new
  let relative = FromAndAfter streamPosition |> Just
  let readDirection = Just Forwards

  performReadStreamEvents ops cfg stream readingRefs entityName streamId limit relative readDirection
    |> Task.mapError (toText .> StorageFailure)


readStreamBackwardFromImpl ::
  Ops ->
  PostgresEventStore ->
  EntityName ->
  StreamId ->
  StreamPosition ->
  Limit ->
  Task Error (Stream (ReadStreamMessage Json.Value))
readStreamBackwardFromImpl ops cfg entityName streamId streamPosition limit = do
  Log.debug [fmt|Reading stream backward: #{toText entityName}/#{toText streamId}|] |> Task.ignoreError
  readingRefs <- newReadingRefs
  stream <- Stream.new
  let relative = Before streamPosition |> Just
  let readDirection = Just Backwards

  performReadStreamEvents ops cfg stream readingRefs entityName streamId limit relative readDirection
    |> Task.mapError (toText .> StorageFailure)


readAllStreamEventsImpl ::
  Ops ->
  PostgresEventStore ->
  EntityName ->
  StreamId ->
  Task Error (Stream (ReadStreamMessage Json.Value))
readAllStreamEventsImpl ops cfg entityName streamId = do
  Log.debug [fmt|Reading all stream events: #{toText entityName}/#{toText streamId}|] |> Task.ignoreError
  readingRefs <- newReadingRefs
  stream <- Stream.new
  let limit = Limit maxValue -- Read all events
  let relative = Just Start
  let readDirection = Just Forwards

  performReadStreamEvents ops cfg stream readingRefs entityName streamId limit relative readDirection
    |> Task.mapError (toText .> StorageFailure)


readAllEventsForwardFromImpl ::
  Ops ->
  PostgresEventStore ->
  StreamPosition ->
  Limit ->
  Task Error (Stream (ReadAllMessage Json.Value))
readAllEventsForwardFromImpl ops config streamPosition limit = do
  Log.debug "Reading global event stream forward" |> Task.ignoreError
  readingRefs <- newReadingRefs
  stream <- Stream.new
  -- FIXME: pass relative properly
  let relative = FromAndAfter streamPosition |> Just
  let readDirection = Just Forwards
  performReadAllStreamEvents ops config stream readingRefs limit relative readDirection Nothing
    |> Task.mapError (toText .> ReadingAllError)


readAllEventsBackwardFromImpl ::
  Ops ->
  PostgresEventStore ->
  StreamPosition ->
  Limit ->
  Task Error (Stream (ReadAllMessage Json.Value))
readAllEventsBackwardFromImpl ops config streamPosition limit = do
  Log.debug "Reading global event stream backward" |> Task.ignoreError
  readingRefs <- newReadingRefs
  stream <- Stream.new
  -- FIXME: pass relative properly
  let relative = Before streamPosition |> Just
  let readDirection = Just Backwards
  performReadAllStreamEvents ops config stream readingRefs limit relative readDirection Nothing
    |> Task.mapError (toText .> ReadingAllError)


readAllEventsForwardFromFilteredImpl ::
  Ops ->
  PostgresEventStore ->
  StreamPosition ->
  Limit ->
  Array EntityName ->
  Task Error (Stream (ReadAllMessage Json.Value))
readAllEventsForwardFromFilteredImpl ops config streamPosition limit entityNames = do
  Log.debug "Reading global event stream forward (filtered)" |> Task.ignoreError
  readingRefs <- newReadingRefs
  stream <- Stream.new
  -- FIXME: pass relative properly
  let relative = FromAndAfter streamPosition |> Just
  let readDirection = Just Forwards
  performReadAllStreamEvents ops config stream readingRefs limit relative readDirection (Just entityNames)
    |> Task.mapError (toText .> ReadingAllError)


readAllEventsBackwardFromFilteredImpl ::
  Ops ->
  PostgresEventStore ->
  StreamPosition ->
  Limit ->
  Array EntityName ->
  Task Error (Stream (ReadAllMessage Json.Value))
readAllEventsBackwardFromFilteredImpl ops config streamPosition limit entityNames = do
  Log.debug "Reading global event stream backward (filtered)" |> Task.ignoreError
  readingRefs <- newReadingRefs
  stream <- Stream.new
  -- FIXME: pass relative properly
  let relative = Before streamPosition |> Just
  let readDirection = Just Backwards
  performReadAllStreamEvents ops config stream readingRefs limit relative readDirection (Just entityNames)
    |> Task.mapError (toText .> ReadingAllError)


data ReadingRefs = ReadingRefs
  { notifiedReadingRef :: Var Bool,
    cancellationRef :: Var Bool
  }


newReadingRefs :: Task Error ReadingRefs
newReadingRefs = do
  notifiedReadingRef <- Var.new False
  cancellationRef <- Var.new False
  Task.yield ReadingRefs {notifiedReadingRef, cancellationRef}


performReadAllStreamEvents ::
  Ops ->
  PostgresEventStore ->
  Stream (ReadAllMessage Json.Value) ->
  ReadingRefs ->
  Limit ->
  Maybe RelativePosition ->
  Maybe ReadDirection ->
  Maybe (Array EntityName) ->
  Task PostgresStoreError (Stream (ReadAllMessage Json.Value))
performReadAllStreamEvents
  ops
  cfg
  stream
  (ReadingRefs {notifiedReadingRef, cancellationRef})
  (Limit limit)
  relative
  readDirection
  entityNames =
    ops |> withConnection cfg \conn -> do
      breakLoopRef <- Var.new False
      remainingLimitRef <- Var.new limit
      let shouldKeepReading = do
            shouldBreak <- Var.get breakLoopRef
            isCancelled <- Var.get cancellationRef
            remainingLimit <- Var.get remainingLimitRef
            Task.yield (not shouldBreak && not isCancelled && remainingLimit > 0)

      positionRef <- Var.new (toPostgresPosition relative readDirection)

      Task.while (shouldKeepReading) do
        selectSession <- Sessions.selectEventBatch positionRef relative readDirection entityNames
        records <-
          selectSession
            |> Sessions.run conn
            |> Task.mapError
              SessionError

        Task.when (records |> Array.isEmpty) do
          breakLoopRef |> Var.set True

        -- Only notify reading started if we have records to process
        Task.unless (records |> Array.isEmpty) do
          hasNotifiedReadingStarted <- Var.get notifiedReadingRef
          Task.unless (hasNotifiedReadingStarted) do
            stream |> Stream.writeItem ReadingStarted
            notifiedReadingRef |> Var.set True

        records |> Task.forEach \record -> do
          let recordId = record.eventId
          let evt :: Result Text (ReadAllMessage Json.Value) = do
                ErasableInternal.validateStorageContext [fmt|event:#{Uuid.toText recordId}|] record.eventData
                m <- Json.decode record.metadata
                -- Use fromTextUnsafe: reading from trusted database where values were validated on insert
                let streamId = record.inlinedStreamId |> StreamId.fromTextUnsafe
                let metadata =
                      m
                        { EventMetadata.globalPosition = Just (StreamPosition record.globalPosition)
                        }
                Event
                  { entityName = record.entityName |> EntityName,
                    streamId,
                    event = record.eventData,
                    metadata
                  }
                  |> AllEvent
                  |> Result.Ok
          remainingLimit <- Var.get remainingLimitRef
          Task.unless (remainingLimit <= 0) do
              case evt of
                Ok goodEvent -> do
                  stream |> Stream.writeItem goodEvent
                  -- Update position for next batch
                  -- For forward: increment by 1 (since we use >= comparison)
                  -- For backward: decrement by 1 (since we use <= comparison for global position)
                  case readDirection of
                    Just Backwards -> positionRef |> Var.set (record.globalPosition - 1)
                    _ -> positionRef |> Var.set (record.globalPosition + 1)
                Err err -> do
                  let entityName = record.entityName
                  let streamId = record.inlinedStreamId
                  let locator = [fmt|#{entityName}#{streamId}|]
                  let toxicEvt =
                        ToxicContents
                          { locator = locator,
                            metadata = record.metadata,
                            globalPosition = (StreamPosition record.globalPosition),
                            localPosition = (StreamPosition record.localPosition),
                            additionalInfo = err
                          }
                          |> ToxicAllEvent
                  stream |> Stream.writeItem toxicEvt
                  -- Update position for next batch
                  -- For forward: increment by 1 (since we use >= comparison)
                  -- For backward: decrement by 1 (since we use <= comparison for global position)
                  case readDirection of
                    Just Backwards -> positionRef |> Var.set (record.globalPosition - 1)
                    _ -> positionRef |> Var.set (record.globalPosition + 1)
              Var.decrement remainingLimitRef

        Task.when (Array.length records < batchSize) do
          breakLoopRef |> Var.set True

      stream |> Stream.end
      Task.yield stream


-- | SubscriptionStore's lower bound is inclusive. A live subscription must
-- ignore a delayed notification for the event already at the high-water mark.
liveStartAfter :: Maybe StreamPosition -> Maybe StreamPosition
liveStartAfter maximumPosition =
  maximumPosition |> Maybe.map (\(StreamPosition position) -> StreamPosition (position + 1))


subscribeToAllEventsImpl ::
  Ops ->
  PostgresEventStore ->
  SubscriptionStore ->
  (Event Json.Value -> Task Text Unit) ->
  Task Error SubscriptionId
subscribeToAllEventsImpl ops cfg store callback = do
  ops |> withConnectionAndError cfg \conn -> do
    currentMaxPosition <-
      Sessions.selectMaxGlobalPosition
        |> Sessions.run conn
        |> Task.mapError (SessionError .> toText .> StorageFailure)
    subscriptionId <-
      store
        |> SubscriptionStore.addGlobalSubscriptionFromPosition (liveStartAfter currentMaxPosition) callback
        |> Task.mapError
          ( \err ->
              SubscriptionStoreError "global" err
                |> toText
                |> SubscriptionError (SubscriptionId "global")
          )
    Log.debug [fmt|Subscription created: #{toText subscriptionId}|] |> Task.ignoreError
    Task.yield subscriptionId


data PostgresReplayPhase
  = PostgresReplaying
  | PostgresLive
  deriving (Eq, Show)


data PostgresReplayState = PostgresReplayState
  { replayPhase :: PostgresReplayPhase,
    replayHighWater :: Maybe StreamPosition,
    replayInbox :: Map StreamPosition (Event Json.Value),
    replayOverflow :: Bool
  }


newtype PostgresReplayCoordinator = PostgresReplayCoordinator
  { replayState :: ConcurrentVar PostgresReplayState
  }


-- | Maximum notification overlap retained before positional reread.
postgresReplayInboxCapacity :: Int
postgresReplayInboxCapacity = 1000


-- | Allocate ordering state for one Postgres positional subscription.
newPostgresReplayCoordinator :: Task w PostgresReplayCoordinator
newPostgresReplayCoordinator = do
  replayState <-
    ConcurrentVar.containing
      PostgresReplayState
        { replayPhase = PostgresReplaying,
          replayHighWater = Nothing,
          replayInbox = Map.empty,
          replayOverflow = False
        }
  Task.yield PostgresReplayCoordinator {replayState}


notifyPostgresSubscriberSafely
  :: (Event Json.Value -> Task Text Unit)
  -> Event Json.Value
  -> Task w Unit
notifyPostgresSubscriberSafely callback event = do
  result <- callback event |> Task.asResult
  case result of
    Ok _ -> Task.yield unit
    Err _ -> do
      Log.warn "Subscription callback failed"
        |> Task.ignoreError
      Task.yield unit


handlePostgresLiveEvent
  :: (Event Json.Value -> Task Text Unit)
  -> PostgresReplayCoordinator
  -> Event Json.Value
  -> Task Text Unit
handlePostgresLiveEvent callback coordinator event = do
  delivery <- coordinator.replayState
    |> ConcurrentVar.modifyReturning (coordinatePostgresLiveEvent event)
  case delivery of
    Just eventToDeliver -> notifyPostgresSubscriberSafely callback eventToDeliver
    Nothing -> Task.yield unit


-- | Decide live delivery without executing subscriber code under replay state.
coordinatePostgresLiveEvent
  :: Event Json.Value
  -> PostgresReplayState
  -> Task w (PostgresReplayState, Maybe (Event Json.Value))
coordinatePostgresLiveEvent event state =
  case event.metadata.globalPosition of
    Nothing -> Task.yield (state, Nothing)
    Just position ->
      if isPostgresReplayDuplicate state position then
        Task.yield (state, Nothing)
      else
        coordinatePostgresReplayPhase event position state


coordinatePostgresReplayPhase
  :: Event Json.Value
  -> StreamPosition
  -> PostgresReplayState
  -> Task w (PostgresReplayState, Maybe (Event Json.Value))
coordinatePostgresReplayPhase event position state =
  case state.replayPhase of
    PostgresReplaying -> bufferPostgresReplayOverlap event position state
    PostgresLive -> Task.yield (state {replayHighWater = Just position}, Just event)


bufferPostgresReplayOverlap
  :: Event Json.Value
  -> StreamPosition
  -> PostgresReplayState
  -> Task w (PostgresReplayState, Maybe (Event Json.Value))
bufferPostgresReplayOverlap event position state =
  if state.replayOverflow || Map.length state.replayInbox >= postgresReplayInboxCapacity then
    Task.yield (state {replayOverflow = True}, Nothing)
  else
    Task.yield
      ( state {replayInbox = state.replayInbox |> Map.set position event}
      , Nothing
      )


-- | True when a global position has already crossed the delivery high-water.
isPostgresReplayDuplicate :: PostgresReplayState -> StreamPosition -> Bool
isPostgresReplayDuplicate state position =
  case state.replayHighWater of
    Just highWater -> position <= highWater
    Nothing -> False


processPostgresReplayEvent
  :: (Event Json.Value -> Task Text Unit)
  -> PostgresReplayCoordinator
  -> Event Json.Value
  -> Task w Unit
processPostgresReplayEvent callback coordinator event = do
  state <- ConcurrentVar.peek coordinator.replayState
  case event.metadata.globalPosition of
    Nothing -> Task.yield unit
    Just position ->
      Task.unless (isPostgresReplayDuplicate state position) do
        notifyPostgresSubscriberSafely callback event
        advancePostgresReplayHighWater coordinator position


-- | Advance the delivered-position watermark monotonically.
advancePostgresReplayHighWater :: PostgresReplayCoordinator -> StreamPosition -> Task w Unit
advancePostgresReplayHighWater coordinator position =
  coordinator.replayState
    |> ConcurrentVar.modify
      ( \current ->
          case current.replayHighWater of
            Just highWater -> current {replayHighWater = Just (max highWater position)}
            Nothing -> current {replayHighWater = Just position}
      )


readPostgresReplayPages
  :: Ops
  -> PostgresEventStore
  -> StreamPosition
  -> Maybe StreamPosition
  -> (Event Json.Value -> Task Text Unit)
  -> PostgresReplayCoordinator
  -> Task Error Unit
readPostgresReplayPages ops cfg startPosition replayEnd callback coordinator = do
  eventStream <- readAllEventsForwardFromImpl ops cfg startPosition (Limit 1000)
  (lastPosition, count) <- consumePostgresReplayPage replayEnd callback coordinator eventStream
  continuePostgresReplay ops cfg replayEnd callback coordinator lastPosition count


-- | Consume one bounded page and retain its last accepted global position.
consumePostgresReplayPage
  :: Maybe StreamPosition
  -> (Event Json.Value -> Task Text Unit)
  -> PostgresReplayCoordinator
  -> Stream (ReadAllMessage Json.Value)
  -> Task Error (Maybe StreamPosition, Int)
consumePostgresReplayPage replayEnd callback coordinator eventStream =
  eventStream
    |> Stream.consume
      (processPostgresReplayMessage replayEnd callback coordinator)
      (Nothing, 0)
    |> Task.mapError StorageFailure


processPostgresReplayMessage
  :: Maybe StreamPosition
  -> (Event Json.Value -> Task Text Unit)
  -> PostgresReplayCoordinator
  -> (Maybe StreamPosition, Int)
  -> ReadAllMessage Json.Value
  -> Task w (Maybe StreamPosition, Int)
processPostgresReplayMessage replayEnd callback coordinator (lastPosition, count) message =
  case message of
    AllEvent event ->
      if withinPostgresReplayEnd replayEnd event then do
        processPostgresReplayEvent callback coordinator event
        Task.yield (event.metadata.globalPosition, count + 1)
      else
        Task.yield (lastPosition, count)
    _ -> Task.yield (lastPosition, count)


-- | Keep historical delivery inside the replay head captured at registration.
withinPostgresReplayEnd :: Maybe StreamPosition -> Event Json.Value -> Bool
withinPostgresReplayEnd replayEnd event =
  case (replayEnd, event.metadata.globalPosition) of
    (Just endPosition, Just eventPosition) -> eventPosition <= endPosition
    (Nothing, _) -> False
    _ -> True


continuePostgresReplay
  :: Ops
  -> PostgresEventStore
  -> Maybe StreamPosition
  -> (Event Json.Value -> Task Text Unit)
  -> PostgresReplayCoordinator
  -> Maybe StreamPosition
  -> Int
  -> Task Error Unit
continuePostgresReplay ops cfg replayEnd callback coordinator lastPosition count =
  Task.unless (count < (1000 :: Int)) do
    case lastPosition of
      Nothing -> Task.yield unit
      Just (StreamPosition position) ->
        readPostgresReplayPages ops cfg (StreamPosition (position + 1)) replayEnd callback coordinator


-- | Atomically begin one Postgres overflow-recovery read.
clearPostgresOverflow :: PostgresReplayCoordinator -> Task w (Bool, Maybe StreamPosition)
clearPostgresOverflow coordinator =
  coordinator.replayState
    |> ConcurrentVar.modifyReturning \state ->
        Task.yield
          ( state {replayOverflow = False}
          , (state.replayOverflow, state.replayHighWater)
          )


stabilizePostgresReplay
  :: Ops
  -> PostgresEventStore
  -> StreamPosition
  -> (Event Json.Value -> Task Text Unit)
  -> PostgresReplayCoordinator
  -> Task Error Unit
stabilizePostgresReplay ops cfg requestedStart callback coordinator = do
  (overflowed, highWater) <- clearPostgresOverflow coordinator
  if overflowed then do
    recoverPostgresReplayOverflow ops cfg requestedStart callback coordinator highWater
    stabilizePostgresReplay ops cfg requestedStart callback coordinator
  else do
    entries <- takePostgresReplayInbox coordinator
    drainPostgresReplayInbox callback coordinator entries
    Task.unless (Array.isEmpty entries) do
      stabilizePostgresReplay ops cfg requestedStart callback coordinator


-- | Recover discarded overlap from the first position not yet delivered.
recoverPostgresReplayOverflow
  :: Ops
  -> PostgresEventStore
  -> StreamPosition
  -> (Event Json.Value -> Task Text Unit)
  -> PostgresReplayCoordinator
  -> Maybe StreamPosition
  -> Task Error Unit
recoverPostgresReplayOverflow ops cfg requestedStart callback coordinator highWater = do
  let catchUpPosition = case highWater of
        Just (StreamPosition position) -> StreamPosition (position + 1)
        Nothing -> requestedStart
  catchUpEnd <-
    ops |> withConnectionAndError cfg \conn -> do
      Sessions.selectMaxGlobalPosition
        |> Sessions.run conn
        |> Task.mapError (toText .> StorageFailure)
  readPostgresReplayPages ops cfg catchUpPosition catchUpEnd callback coordinator


-- | Snapshot and clear pending overlap while retaining replay mode.
takePostgresReplayInbox :: PostgresReplayCoordinator -> Task w (Array (StreamPosition, Event Json.Value))
takePostgresReplayInbox coordinator =
  coordinator.replayState
    |> ConcurrentVar.modifyReturning \state -> do
        let pendingEntries = state.replayInbox |> Map.entries
        if Array.isEmpty pendingEntries then
          Task.yield
            ( state
                { replayPhase = PostgresLive
                , replayInbox = Map.empty
                , replayOverflow = False
                }
            , pendingEntries
            )
        else
          Task.yield (state {replayInbox = Map.empty}, pendingEntries)


drainPostgresReplayInbox
  :: (Event Json.Value -> Task Text Unit)
  -> PostgresReplayCoordinator
  -> Array (StreamPosition, Event Json.Value)
  -> Task w Unit
drainPostgresReplayInbox callback coordinator entries =
  entries
    |> Task.forEach (\(_, pendingEvent) -> processPostgresReplayEvent callback coordinator pendingEvent)


runPostgresReplay
  :: Ops
  -> PostgresEventStore
  -> StreamPosition
  -> Maybe StreamPosition
  -> (Event Json.Value -> Task Text Unit)
  -> PostgresReplayCoordinator
  -> Task Error Unit
runPostgresReplay ops cfg startPosition replayEnd callback coordinator = do
  readPostgresReplayPages ops cfg startPosition replayEnd callback coordinator
  stabilizePostgresReplay ops cfg startPosition callback coordinator


subscribeToAllEventsFromPositionImpl ::
  Ops ->
  PostgresEventStore ->
  SubscriptionStore ->
  StreamPosition ->
  (Event Json.Value -> Task Text Unit) ->
  Task Error SubscriptionId
subscribeToAllEventsFromPositionImpl ops cfg store startPosition callback = do
  currentMaxPosition <-
    ops |> withConnectionAndError cfg \conn -> do
      Sessions.selectMaxGlobalPosition
        |> Sessions.run conn
        |> Task.mapError (toText .> StorageFailure)
  coordinator <- newPostgresReplayCoordinator
  let orderedCallback = handlePostgresLiveEvent callback coordinator
  let liveStart = liveStartAfter currentMaxPosition
  subscriptionId <-
    store
      |> SubscriptionStore.addGlobalSubscriptionFromPosition liveStart orderedCallback
      |> Task.mapError (\err -> SubscriptionError (SubscriptionId "fromPosition") (err |> toText))
  startPostgresReplayTask ops cfg store startPosition (liveStartAfter currentMaxPosition) callback coordinator subscriptionId
  Log.debug [fmt|Subscription created: #{toText subscriptionId}|] |> Task.ignoreError
  Task.yield subscriptionId


-- | Run replay asynchronously and remove subscriptions that cannot catch up.
startPostgresReplayTask
  :: Ops
  -> PostgresEventStore
  -> SubscriptionStore
  -> StreamPosition
  -> Maybe StreamPosition
  -> (Event Json.Value -> Task Text Unit)
  -> PostgresReplayCoordinator
  -> SubscriptionId
  -> Task Error Unit
startPostgresReplayTask ops cfg store startPosition replayEnd callback coordinator subscriptionId = do
  let replayTask = do
        replayResult <- runPostgresReplay ops cfg startPosition replayEnd callback coordinator |> Task.asResult
        case replayResult of
          Ok _ -> Task.yield unit
          Err _ -> removeFailedPostgresSubscription store subscriptionId
  AsyncTask.run replayTask |> discard


removeFailedPostgresSubscription
  :: SubscriptionStore
  -> SubscriptionId
  -> Task w Unit
removeFailedPostgresSubscription store subscriptionId = do
  removalResult <- SubscriptionStore.removeSubscription subscriptionId store |> Task.asResult
  case removalResult of
    Ok _ ->
      Log.warn [fmt|Positional subscription replay failed; removed #{toText subscriptionId}|]
        |> Task.ignoreError
    Err _ ->
      Log.warn [fmt|Positional subscription replay failed and removal failed for #{toText subscriptionId}|]
        |> Task.ignoreError


subscribeToAllEventsFromStartImpl ::
  Ops ->
  PostgresEventStore ->
  SubscriptionStore ->
  (Event Json.Value -> Task Text Unit) ->
  Task Error SubscriptionId
subscribeToAllEventsFromStartImpl ops cfg store callback = do
  -- Subscribe from the very beginning (position 0)
  subscribeToAllEventsFromPositionImpl ops cfg store (StreamPosition 0) callback


subscribeToEntityEventsImpl ::
  Ops ->
  PostgresEventStore ->
  SubscriptionStore ->
  EntityName ->
  (Event Json.Value -> Task Text Unit) ->
  Task Error SubscriptionId
subscribeToEntityEventsImpl ops cfg store entityName callback =
  ops |> withConnectionAndError cfg \conn -> do
    currentMaxPosition <-
      Sessions.selectMaxGlobalPosition
        |> Sessions.run conn
        |> Task.mapError (toText .> StorageFailure)
    subscriptionId <-
      store
        |> SubscriptionStore.addEntitySubscriptionFromPosition entityName (liveStartAfter currentMaxPosition) callback
        |> Task.mapError (\err -> SubscriptionError (SubscriptionId "entity") (err |> toText))
    Log.debug [fmt|Subscription created: #{toText subscriptionId}|] |> Task.ignoreError
    Task.yield subscriptionId


subscribeToStreamEventsImpl ::
  Ops ->
  PostgresEventStore ->
  SubscriptionStore ->
  EntityName ->
  StreamId ->
  (Event Json.Value -> Task Text Unit) ->
  Task Error SubscriptionId
subscribeToStreamEventsImpl ops cfg store entityName streamId callback =
  ops |> withConnectionAndError cfg \conn -> do
    -- Subscribe to the stream-specific notification channel
    streamSettings <-
      connectionSettingsOrThrow cfg
        |> Task.mapError (\err -> SubscriptionError (SubscriptionId "stream") err)
    connection <-
      HasqlConnection.acquire streamSettings
        |> Task.fromIOEither
        |> Task.mapError (\err -> SubscriptionError (SubscriptionId "stream") (err |> toText))
    Notifications.subscribeToStream connection streamId
      |> Task.mapError StorageFailure

    currentMaxPosition <-
      Sessions.selectMaxGlobalPosition
        |> Sessions.run conn
        |> Task.mapError (toText .> StorageFailure)

    -- Release the dedicated per-stream connection when this subscription is
    -- removed. Owned by the SubscriptionId, run best-effort on unsubscribe
    -- (ADR-0063 §3).
    let releaseConnection = HasqlConnection.release connection |> Task.fromIO

    subscriptionId <-
      store
        |> SubscriptionStore.addStreamSubscriptionWithCleanup entityName streamId (liveStartAfter currentMaxPosition) releaseConnection callback
        |> Task.mapError (\err -> SubscriptionError (SubscriptionId "stream") (err |> toText))
    Log.debug [fmt|Subscription created: #{toText subscriptionId}|] |> Task.ignoreError
    Task.yield subscriptionId


unsubscribeImpl :: SubscriptionStore -> SubscriptionId -> Task Error Unit
unsubscribeImpl store id =
  store
    |> SubscriptionStore.removeSubscription id
    |> Task.mapError (\err -> SubscriptionError id (err |> toText))


truncateStreamImpl :: Ops -> PostgresEventStore -> EntityName -> StreamId -> StreamPosition -> Task Error Unit
truncateStreamImpl ops cfg entityName streamId truncateBefore = do
  res <-
    truncateStreamGo ops cfg entityName streamId truncateBefore
      |> Task.asResult
  case res of
    Ok _ ->
      Task.yield unit
    Err err ->
      Task.throw (StorageFailure (toText err))


truncateStreamGo ::
  Ops -> PostgresEventStore -> EntityName -> StreamId -> StreamPosition -> Task PostgresStoreError Unit
truncateStreamGo ops cfg entityName streamId truncateBefore =
  ops |> withConnection cfg \conn -> do
    Sessions.truncateStreamSession entityName streamId truncateBefore
      |> Sessions.run conn
      |> Task.mapError SessionError


performReadStreamEvents ::
  Ops ->
  PostgresEventStore ->
  Stream (ReadStreamMessage Json.Value) ->
  ReadingRefs ->
  EntityName ->
  StreamId ->
  Limit ->
  Maybe RelativePosition ->
  Maybe ReadDirection ->
  Task PostgresStoreError (Stream (ReadStreamMessage Json.Value))
performReadStreamEvents
  ops
  cfg
  stream
  (ReadingRefs {notifiedReadingRef, cancellationRef})
  entityName
  streamId
  (Limit limit)
  relative
  readDirection =
    ops |> withConnection cfg \conn -> do
      breakLoopRef <- Var.new False
      remainingLimitRef <- Var.new limit

      let shouldKeepReading = do
            shouldBreak <- Var.get breakLoopRef
            isCancelled <- Var.get cancellationRef
            remainingLimit <- Var.get remainingLimitRef
            Task.yield (not shouldBreak && not isCancelled && remainingLimit > 0)

      -- Determine starting position based on relative position
      let streamPosition =
            case relative of
              Just (FromAndAfter (StreamPosition p)) -> p
              Just (Before (StreamPosition p)) -> p
              Just Start -> 0
              Just End -> maxValue
              Nothing -> 0

      positionRef <- Var.new streamPosition
      -- Track if this is the first batch to use relative position correctly
      isFirstBatchRef <- Var.new True

      Task.while (shouldKeepReading) do
        isFirstBatch <- Var.get isFirstBatchRef
        -- Use the original relative position for the first batch, then switch to position-based
        currentRelative <-
          if isFirstBatch
            then Task.yield relative
            else do
              -- For subsequent batches, use FromAndAfter with current position
              -- The position has already been incremented, so this avoids duplicates
              currentPos <- Var.get positionRef
              Task.yield (Just (FromAndAfter (StreamPosition currentPos)))
        selectSession <- Sessions.selectStreamEventBatch positionRef entityName streamId currentRelative readDirection
        records <-
          selectSession
            |> Sessions.run conn
            |> Task.mapError SessionError

        -- Mark that we've completed the first batch
        Task.when (isFirstBatch) do
          isFirstBatchRef |> Var.set False

        Task.when (records |> Array.isEmpty) do
          breakLoopRef |> Var.set True

        -- Only notify reading started if we have records to process
        Task.unless (records |> Array.isEmpty) do
          hasNotifiedReadingStarted <- Var.get notifiedReadingRef
          Task.unless (hasNotifiedReadingStarted) do
            stream |> Stream.writeItem StreamReadingStarted
            notifiedReadingRef |> Var.set True

        records |> Task.forEach \record -> do
          let recordId = record.eventId
          let evt :: Result Text (ReadStreamMessage Json.Value) = do
                ErasableInternal.validateStorageContext [fmt|event:#{Uuid.toText recordId}|] record.eventData
                m <- Json.decode record.metadata
                let metadata =
                      m
                        { EventMetadata.globalPosition = Just (StreamPosition record.globalPosition),
                          EventMetadata.localPosition = Just (StreamPosition record.localPosition)
                        }
                Event
                  { entityName,
                    streamId,
                    event = record.eventData,
                    metadata
                  }
                  |> StreamEvent
                  |> Result.Ok

          remainingLimit <- Var.get remainingLimitRef
          Task.unless (remainingLimit <= 0) do
              case evt of
                Ok goodEvent -> do
                  stream |> Stream.writeItem goodEvent
                  -- Update position for next batch
                  -- For forward: increment by 1 (since we use >= comparison)
                  -- For backward: keep same position (since we use < comparison which already excludes it)
                  case readDirection of
                    Just Backwards -> positionRef |> Var.set record.localPosition
                    _ -> positionRef |> Var.set (record.localPosition + 1)
                Err err -> do
                  let locator = [fmt|#{EntityName.toText entityName}#{StreamId.toText streamId}|]
                  let toxicEvt =
                        ToxicContents
                          { locator = locator,
                            metadata = record.metadata,
                            globalPosition = StreamPosition record.globalPosition,
                            localPosition = StreamPosition record.localPosition,
                            additionalInfo = err
                          }
                          |> ToxicStreamEvent
                  stream |> Stream.writeItem toxicEvt
                  -- Update position for next batch
                  -- For forward: increment by 1 (since we use >= comparison)
                  -- For backward: keep same position (since we use < comparison which already excludes it)
                  case readDirection of
                    Just Backwards -> positionRef |> Var.set record.localPosition
                    _ -> positionRef |> Var.set (record.localPosition + 1)
              Var.decrement remainingLimitRef

        -- Check if we got fewer records than batch size (means we're at the end)
        Task.when (Array.length records < batchSize) do
          breakLoopRef |> Var.set True

      stream |> Stream.end
      Task.yield stream

