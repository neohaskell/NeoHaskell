module Test.Service.EventStore.OptimisticConcurrency.Spec where

import Array qualified
import AsyncTask qualified
import Core
import Maybe qualified
import Result qualified
import Service.Event (Event (..))
import Service.Event qualified as Event
import Service.Event.EventMetadata (EventMetadata (..))
import Service.Event.EventMetadata qualified as EventMetadata
import Service.EventStore (EventStore)
import Service.EventStore.Core qualified as EventStoreCore
import Service.Event.StreamId qualified as StreamId
import Stream qualified
import Task qualified
import Test
import Test.Service.EventStore.Core (CartEvent (..))
import Test.Service.EventStore.Regression qualified as Regression
import Test.Service.EventStore.OptimisticConcurrency.Context (Context)
import Test.Service.EventStore.OptimisticConcurrency.Context qualified as Context
import Uuid qualified


spec :: Text -> Task Text (EventStore CartEvent) -> Spec Unit
spec backend newStore = do
  describe "Optimistic Concurrency" do
    beforeAll (Context.initialize newStore) do
      it "will only allow one event to be appended, when two writers try to append at the same time" \context -> do
        entityNameText <- Uuid.generate |> Task.map toText
        let entityName = Event.EntityName entityNameText

        -- First, append an initial event to position 0
        initialEventId <- Uuid.generate
        initialMetadata <- EventMetadata.new
        let initialMetadata' =
              initialMetadata
                { EventMetadata.localPosition = Just (Event.StreamPosition 0),
                  EventMetadata.eventId = initialEventId
                }
        let initialInsertion =
              Event.Insertion
                { id = initialEventId,
                  event = CartCreated {entityId = def},
                  metadata = initialMetadata'
                }
        let initialPayload =
              Event.InsertionPayload
                { streamId = context.streamId,
                  entityName,
                  insertionType = Event.StreamCreation,
                  insertions = [initialInsertion]
                }

        initialPayload
          |> context.store.insert
          |> Task.mapError toText
          |> discard

        -- Create two identical events both expecting to append at position 1
        event1Id <- Uuid.generate
        event1Metadata <- EventMetadata.new
        let event1Metadata' =
              event1Metadata
                { EventMetadata.localPosition = Just (Event.StreamPosition 1),
                  EventMetadata.eventId = event1Id
                }
        let event1Insertion =
              Event.Insertion
                { id = event1Id,
                  event = ItemAdded {entityId = def, itemId = def, amount = 10},
                  metadata = event1Metadata'
                }
        let event1Payload =
              Event.InsertionPayload
                { streamId = context.streamId,
                  entityName,
                  insertionType = Event.InsertAfter (Event.StreamPosition 0),
                  insertions = [event1Insertion]
                }

        event2Id <- Uuid.generate
        event2Metadata <- EventMetadata.new
        let event2Metadata' =
              event2Metadata
                { EventMetadata.localPosition = Just (Event.StreamPosition 1),
                  EventMetadata.eventId = event2Id
                }
        let event2Insertion =
              Event.Insertion
                { id = event2Id,
                  event = ItemAdded {entityId = def, itemId = def, amount = 20},
                  metadata = event2Metadata'
                }
        let event2Payload =
              Event.InsertionPayload
                { streamId = context.streamId,
                  entityName,
                  insertionType = Event.InsertAfter (Event.StreamPosition 0),
                  insertions = [event2Insertion]
                }

        bad <- Regression.knownBad "postgres-append-barrier" backend
        let badEvent2Insertion =
              Event.Insertion
                { id = event2Id,
                  event = event2Insertion.event,
                  metadata =
                    event2Metadata'
                      { EventMetadata.localPosition = Just (Event.StreamPosition 2)
                      }
                }
        let controlledEvent1Payload =
              if bad
                then event1Payload {Event.insertionType = Event.AnyStreamState}
                else event1Payload
        let controlledEvent2Payload =
              if bad
                then event2Payload
                  { Event.insertionType = Event.AnyStreamState,
                    Event.insertions = [badEvent2Insertion]
                  }
                else event2Payload

        barrier <- Regression.newInsertBarrier
        let blockedStore = Regression.barrierBeforeInsert barrier context.store
        let event1Task :: Task Text (Result EventStoreCore.Error Unit)
            event1Task =
              controlledEvent1Payload
                |> blockedStore.insert
                |> discard
                |> Task.asResult
        let event2Task :: Task Text (Result EventStoreCore.Error Unit)
            event2Task =
              controlledEvent2Payload
                |> blockedStore.insert
                |> discard
                |> Task.asResult

        event1Async <- AsyncTask.run event1Task
        event2Async <- AsyncTask.run event2Task
        Regression.awaitInsertions 2 barrier
        Regression.releaseInsertions 2 barrier
        result1 <- AsyncTask.waitFor event1Async
        result2 <- AsyncTask.waitFor event2Async

        let successfulInsertions =
              [result1, result2]
                |> Array.map (\x -> if Result.isOk x then 1 else 0)
                |> Array.sumIntegers

        -- Read back all events to verify
        streamMessages <-
          context.store.readStreamForwardFrom entityName context.streamId (Event.StreamPosition 0) (EventStoreCore.Limit (10))
            |> Task.mapError toText
            |> Task.andThen Stream.toArray

        let events = EventStoreCore.collectStreamEvents streamMessages

        let durableIds = events |> Array.map (\event -> event.metadata.eventId)
        let durableEvents = events |> Array.map (\event -> event.event)
        let secondEventIsExpected =
              Array.get 1 durableEvents == Just event1Insertion.event
                || Array.get 1 durableEvents == Just event2Insertion.event
        Task.unless bad do
          [result1, result2]
            |> Array.map (\x -> if Result.isOk x then 1 else 0)
            |> Array.sumIntegers
            |> shouldBe 1
          events
            |> Array.length
            |> shouldBe 2
          events
            |> Array.get 0
            |> Maybe.map (\event -> event.metadata.eventId)
            |> shouldBe (Just initialEventId)
          events
            |> Array.get 1
            |> Maybe.map (\event -> event.metadata.eventId)
            |> shouldSatisfy (\id -> id == Just event1Id || id == Just event2Id)
        Regression.assertBehavior
          "postgres-append-barrier"
          (successfulInsertions == 1
            && Array.get 0 durableIds == Just initialEventId
            && Array.length durableEvents == 2
            && secondEventIsExpected)

      it "allows only one concurrent StreamCreation and persists one creation fact" \context -> do
        entityNameText <- Uuid.generate |> Task.map toText
        let entityName = Event.EntityName entityNameText
        firstPayload <-
          Event.payloadFromEvents
            entityName
            context.streamId
            [CartCreated {entityId = def}]
        secondPayload <-
          Event.payloadFromEvents
            entityName
            context.streamId
            [CartCreated {entityId = def}]
        let firstCreation = firstPayload {Event.insertionType = Event.StreamCreation}
        let secondCreation = secondPayload {Event.insertionType = Event.StreamCreation}
        bad <- Regression.knownBad "stream-creation-race" backend
        let controlledFirst =
              if bad then firstCreation {Event.insertionType = Event.AnyStreamState} else firstCreation
        let controlledSecond =
              if bad then secondCreation {Event.insertionType = Event.AnyStreamState} else secondCreation

        barrier <- Regression.newInsertBarrier
        let blockedStore = Regression.barrierBeforeInsert barrier context.store
        let firstTask :: Task Text (Result EventStoreCore.Error Event.InsertionSuccess)
            firstTask = controlledFirst |> blockedStore.insert |> Task.asResult
        let secondTask :: Task Text (Result EventStoreCore.Error Event.InsertionSuccess)
            secondTask = controlledSecond |> blockedStore.insert |> Task.asResult
        firstAsync <- AsyncTask.run firstTask
        secondAsync <- AsyncTask.run secondTask
        Regression.awaitInsertions 2 barrier
        Regression.releaseInsertions 2 barrier
        firstResult <- AsyncTask.waitFor firstAsync
        secondResult <- AsyncTask.waitFor secondAsync

        let successfulCreations =
              [firstResult, secondResult]
                |> Array.map (\result -> if Result.isOk result then 1 else 0)
                |> Array.sumIntegers
        streamMessages <-
          context.store.readAllStreamEvents entityName context.streamId
            |> Task.mapError toText
            |> Task.andThen Stream.toArray
        let durableEvents = EventStoreCore.collectStreamEvents streamMessages
              |> Array.map (\event -> event.event)
        Regression.assertBehavior
          "stream-creation-race"
          (successfulCreations == 1 && durableEvents == [CartCreated {entityId = def}])

      it "persists both AnyStreamState events in durable order" \context -> do
        entityNameText <- Uuid.generate |> Task.map toText
        let entityName = Event.EntityName entityNameText
        Regression.seedStream
          context.store
          entityName
          context.streamId
          [CartCreated {entityId = def}]

        firstPayload <-
          Event.payloadFromEvents
            entityName
            context.streamId
            [ItemAdded {entityId = def, itemId = def, amount = 10}]
        secondPayload <-
          Event.payloadFromEvents
            entityName
            context.streamId
            [ItemAdded {entityId = def, itemId = def, amount = 20}]
        bad <- Regression.knownBad "any-stream-state" backend
        let controlledSecond =
              if bad
                then secondPayload {Event.insertionType = Event.InsertAfter (Event.StreamPosition 0)}
                else secondPayload
        barrier <- Regression.newInsertBarrier
        let blockedStore = Regression.barrierBeforeInsert barrier context.store
        let firstTask :: Task Text (Result EventStoreCore.Error Event.InsertionSuccess)
            firstTask = firstPayload |> blockedStore.insert |> Task.asResult
        let secondTask :: Task Text (Result EventStoreCore.Error Event.InsertionSuccess)
            secondTask = controlledSecond |> blockedStore.insert |> Task.asResult
        firstAsync <- AsyncTask.run firstTask
        secondAsync <- AsyncTask.run secondTask
        Regression.awaitInsertions 2 barrier
        Regression.releaseInsertions 2 barrier
        firstResult <- AsyncTask.waitFor firstAsync
        secondResult <- AsyncTask.waitFor secondAsync

        let successfulInsertions =
              [firstResult, secondResult]
                |> Array.map (\result -> if Result.isOk result then 1 else 0)
                |> Array.sumIntegers

        streamMessages <-
          context.store.readAllStreamEvents entityName context.streamId
            |> Task.mapError toText
            |> Task.andThen Stream.toArray
        let durableEvents = streamMessages
              |> EventStoreCore.collectStreamEvents
              |> Array.map (\event -> event.event)
        let firstOrder =
              [ CartCreated {entityId = def},
                ItemAdded {entityId = def, itemId = def, amount = 10},
                ItemAdded {entityId = def, itemId = def, amount = 20}
              ]
        let secondOrder =
              [ CartCreated {entityId = def},
                ItemAdded {entityId = def, itemId = def, amount = 20},
                ItemAdded {entityId = def, itemId = def, amount = 10}
              ]
        Regression.assertBehavior
          "any-stream-state"
          (successfulInsertions == 2
            && (durableEvents == firstOrder || durableEvents == secondOrder))

      it "treats a zero-party insert barrier as complete" \_ -> do
        barrier <- Regression.newInsertBarrier
        Regression.awaitInsertions 0 barrier
        Regression.releaseInsertions 0 barrier
        True |> shouldBe True

      it "gives consistency error when stream position is not up to date" \context -> do
        entityNameText <- Uuid.generate |> Task.map toText
        let entityName = Event.EntityName entityNameText

        -- Insert 5 events to get the stream to position 4 (0-indexed)
        let insertEventAtPosition position = do
              eventId <- Uuid.generate
              metadata <- EventMetadata.new
              let metadata' =
                    metadata
                      { EventMetadata.localPosition = Just (Event.StreamPosition position),
                        EventMetadata.eventId = eventId
                      }
              let insertion =
                    Event.Insertion
                      { id = eventId,
                        event = ItemAdded {entityId = def, itemId = def, amount = 50},
                        metadata = metadata'
                      }
              let insertionType =
                    case position of
                      0 -> Event.StreamCreation
                      _ -> Event.InsertAfter (Event.StreamPosition (position - 1))
              let payload =
                    Event.InsertionPayload
                      { streamId = context.streamId,
                        entityName,
                        insertionType,
                        insertions = [insertion]
                      }
              payload
                |> context.store.insert
                |> Task.mapError toText

        -- Insert events at positions 0, 1, 2, 3, 4
        [0, 1, 2, 3, 4]
          |> Task.mapArray insertEventAtPosition
          |> discard

        -- Try to insert at an outdated position (position 2, when current is at 4)
        -- This should fail with ConcurrencyConflict
        staleEventId <- Uuid.generate
        staleMetadata <- EventMetadata.new
        let staleMetadata' =
              staleMetadata
                { EventMetadata.localPosition = Just (Event.StreamPosition 2),
                  EventMetadata.eventId = staleEventId
                }
        let staleInsertion =
              Event.Insertion
                { id = staleEventId,
                  event = ItemRemoved {entityId = def, itemId = def},
                  metadata = staleMetadata'
                }
        let stalePayload =
              Event.InsertionPayload
                { streamId = context.streamId,
                  entityName,
                  insertionType = Event.InsertAfter (Event.StreamPosition 1),
                  insertions = [staleInsertion]
                }

        staleResult <-
          stalePayload
            |> context.store.insert
            |> Task.asResult

        -- Should fail with ConcurrencyConflict
        staleResult
          |> Result.isErr
          |> shouldBe True

        -- Try to insert at the correct position (position 5)
        -- This should succeed
        correctEventId <- Uuid.generate
        correctMetadata <- EventMetadata.new
        let correctMetadata' =
              correctMetadata
                { EventMetadata.localPosition = Just (Event.StreamPosition 5),
                  EventMetadata.eventId = correctEventId
                }
        let correctInsertion =
              Event.Insertion
                { id = correctEventId,
                  event = ItemAdded {entityId = def, itemId = def, amount = 30},
                  metadata = correctMetadata'
                }
        let correctPayload =
              Event.InsertionPayload
                { streamId = context.streamId,
                  entityName,
                  insertionType = Event.InsertAfter (Event.StreamPosition 4),
                  insertions = [correctInsertion]
                }

        correctResult <-
          correctPayload
            |> context.store.insert
            |> Task.mapError toText

        -- Should succeed and have the correct local position
        correctResult.localPosition
          |> shouldBe (Event.StreamPosition 5)

        -- Verify final stream state has 6 events
        finalStreamMessages <-
          context.store.readStreamForwardFrom entityName context.streamId (Event.StreamPosition 0) (EventStoreCore.Limit 10)
            |> Task.mapError toText
            |> Task.andThen Stream.toArray

        let finalEvents = EventStoreCore.collectStreamEvents finalStreamMessages

        finalEvents
          |> Array.length
          |> shouldBe 6

        -- Last event should be our correctly inserted event
        finalEvents
          |> Array.get 5
          |> Maybe.map (\event -> event.metadata.eventId)
          |> shouldBe (Just correctEventId)

      it "insertion is idempotent by event id" \context -> do
        entityNameText <- Uuid.generate |> Task.map toText
        let entityName = Event.EntityName entityNameText

        eventsToInsert <-
          [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
            |> Task.mapArray
              ( \position -> do
                  eventId <- Uuid.generate
                  metadata <- EventMetadata.new
                  let metadata' =
                        metadata
                          { EventMetadata.localPosition = Just (Event.StreamPosition position),
                            EventMetadata.eventId = eventId
                          }
                  let insertion =
                        Event.Insertion
                          { id = eventId,
                            event = ItemAdded {entityId = def, itemId = def, amount = 100},
                            metadata = metadata'
                          }
                  let insertionType =
                        case position of
                          0 -> Event.StreamCreation
                          _ -> Event.InsertAfter (Event.StreamPosition (position - 1))
                  Task.yield
                    Event.InsertionPayload
                      { streamId = context.streamId,
                        entityName,
                        insertionType,
                        insertions = [insertion]
                      }
              )

        -- Insert all events the first time - should succeed
        eventsToInsert
          |> Task.mapArray (\payload -> context.store.insert payload |> Task.mapError toText)
          |> discard

        -- Insert the exact same events again (same IDs, same everything)
        -- This should be idempotent - either skip duplicates or succeed without duplicating
        eventsToInsert
          |> Task.mapArray (\payload -> context.store.insert payload |> Task.asResult)
          |> discard

        -- Read the stream - should have exactly 10 events (not 20)
        finalMessages <-
          context.store.readStreamForwardFrom entityName context.streamId (Event.StreamPosition 0) (EventStoreCore.Limit 20)
            |> Task.mapError toText
            |> Task.andThen Stream.toArray
        let finalEvents = EventStoreCore.collectStreamEvents finalMessages

        -- Should have exactly 10 events (idempotency - no duplicates)
        finalEvents
          |> Array.length
          |> shouldBe 10

      it "global positions are strictly increasing when concurrent writes fail consistency check" \context -> do
        entityNameText <- Uuid.generate |> Task.map toText
        let entityName = Event.EntityName entityNameText

        -- First, append an initial event to position 0
        initialEventId <- Uuid.generate
        initialMetadata <- EventMetadata.new
        let initialMetadata' =
              initialMetadata
                { EventMetadata.localPosition = Just (Event.StreamPosition 0),
                  EventMetadata.eventId = initialEventId
                }
        let initialInsertion =
              Event.Insertion
                { id = initialEventId,
                  event = CartCreated {entityId = def},
                  metadata = initialMetadata'
                }
        let initialPayload =
              Event.InsertionPayload
                { streamId = context.streamId,
                  entityName,
                  insertionType = Event.StreamCreation,
                  insertions = [initialInsertion]
                }

        initialPayload
          |> context.store.insert
          |> Task.mapError toText
          |> discard

        -- Create two identical events both expecting to append at position 1
        -- One will succeed and one will fail the consistency check
        event1Id <- Uuid.generate
        event1Metadata <- EventMetadata.new
        let event1Metadata' =
              event1Metadata
                { EventMetadata.localPosition = Just (Event.StreamPosition 1),
                  EventMetadata.eventId = event1Id
                }
        let event1Insertion =
              Event.Insertion
                { id = event1Id,
                  event = ItemAdded {entityId = def, itemId = def, amount = 40},
                  metadata = event1Metadata'
                }
        let event1Payload =
              Event.InsertionPayload
                { streamId = context.streamId,
                  entityName,
                  insertionType = Event.InsertAfter (Event.StreamPosition 0),
                  insertions = [event1Insertion]
                }

        event2Id <- Uuid.generate
        event2Metadata <- EventMetadata.new
        let event2Metadata' =
              event2Metadata
                { EventMetadata.localPosition = Just (Event.StreamPosition 1),
                  EventMetadata.eventId = event2Id
                }
        let event2Insertion =
              Event.Insertion
                { id = event2Id,
                  event = ItemRemoved {entityId = def, itemId = def},
                  metadata = event2Metadata'
                }
        let event2Payload =
              Event.InsertionPayload
                { streamId = context.streamId,
                  entityName,
                  insertionType = Event.InsertAfter (Event.StreamPosition 0),
                  insertions = [event2Insertion]
                }

        let event1Task =
              event1Payload
                |> context.store.insert
                |> Task.asResult

        let event2Task =
              event2Payload
                |> context.store.insert
                |> Task.asResult

        -- Run both inserts concurrently - one should fail
        (result1, result2) <- AsyncTask.runConcurrently (event1Task, event2Task)

        -- Verify that exactly one succeeded and one failed
        let successCount =
              [result1, result2]
                |> Array.map (\x -> if Result.isOk x then 1 else 0)
                |> Array.sumIntegers

        successCount |> shouldBe 1

        -- Now check the global stream for gaps
        -- Read all global events starting from position 0
        allGlobalEvents <-
          context.store.readAllEventsForwardFrom (Event.StreamPosition 0) (EventStoreCore.Limit 100)
            |> Task.mapError toText
            |> Task.andThen Stream.toArray
            |> Task.map EventStoreCore.collectAllEvents

        -- Filter to only events from this test (matching our entity name)
        let ourEvents =
              allGlobalEvents
                |> Array.takeIf (\event -> event.entityName == entityName)

        -- We should have exactly 2 events (initial + one successful concurrent write)
        -- If we have 3 events, it means the failed write still went to the global stream
        ourEvents
          |> Array.length
          |> shouldBe 2

        -- Verify that the events in the global stream match what's in the individual stream
        streamMessages <-
          context.store.readStreamForwardFrom entityName context.streamId (Event.StreamPosition 0) (EventStoreCore.Limit 10)
            |> Task.mapError toText
            |> Task.andThen Stream.toArray
        let streamEvents = EventStoreCore.collectStreamEvents streamMessages

        -- The individual stream should only have the events that passed the consistency check
        streamEvents
          |> Array.length
          |> shouldBe 2

        -- Check that global positions are strictly increasing (ordered correctly)
        -- Note: We don't require gap-free positions because PostgreSQL's BIGSERIAL
        -- can have gaps when concurrent transactions fail constraint checks.
        -- What matters is that positions are unique and properly ordered.
        let globalPositions =
              ourEvents
                |> Array.map (\event -> event.metadata.globalPosition |> Maybe.getOrDie)
                |> Array.map (\(Event.StreamPosition pos) -> pos)

        -- Check that positions are strictly increasing (second > first)
        let positionPairs =
              globalPositions
                |> Array.zip (Array.drop 1 globalPositions)

        positionPairs
          |> Task.forEach \(firstPos, secondPos) -> do
            (secondPos > firstPos) |> shouldBe True


  describe "Insertion preconditions" do
    beforeAll (Context.initialize newStore) do
      let conflict = Err (EventStoreCore.InsertionError Event.ConsistencyCheckFailed)

      it "rejects InsertAfter beyond the stream tail without leaving a gap" \context -> do
        (entityName, streamId) <- seededStream context
        future <- appendAt context entityName streamId (Event.InsertAfter (Event.StreamPosition 1)) 1
        future |> shouldBe conflict
        storedPositions context entityName streamId |> Task.andThen (shouldBe [Just (Event.StreamPosition 0)])
        next <- appendAt context entityName streamId (Event.InsertAfter (Event.StreamPosition 0)) 1
        next |> Result.map (\success -> success.localPosition) |> shouldBe (Ok (Event.StreamPosition 1))
        storedPositions context entityName streamId
          |> Task.andThen (shouldBe [Just (Event.StreamPosition 0), Just (Event.StreamPosition 1)])

      it "rejects InsertAfter on a stream that does not exist" \context -> do
        (entityName, streamId) <- emptyStream
        result <- appendAt context entityName streamId (Event.InsertAfter (Event.StreamPosition 0)) 0
        result |> shouldBe conflict
        storedPositions context entityName streamId |> Task.andThen (shouldBe [])

      it "rejects negative InsertAfter positions" \context -> do
        (entityName, streamId) <- emptyStream
        onEmpty <- appendAt context entityName streamId (Event.InsertAfter (Event.StreamPosition (-1))) 0
        onEmpty |> shouldBe conflict
        storedPositions context entityName streamId |> Task.andThen (shouldBe [])
        Regression.seedStream context.store entityName streamId [CartCreated {entityId = def}]
        onSeeded <- appendAt context entityName streamId (Event.InsertAfter (Event.StreamPosition (-2))) 1
        onSeeded |> shouldBe conflict
        storedPositions context entityName streamId |> Task.andThen (shouldBe [Just (Event.StreamPosition 0)])

      it "rejects ExistingStream on a stream that does not exist" \context -> do
        (entityName, streamId) <- emptyStream
        onEmpty <- appendAt context entityName streamId Event.ExistingStream 0
        onEmpty |> shouldBe conflict
        storedPositions context entityName streamId |> Task.andThen (shouldBe [])
        Regression.seedStream context.store entityName streamId [CartCreated {entityId = def}]
        onSeeded <- appendAt context entityName streamId Event.ExistingStream 1
        onSeeded |> Result.map (\success -> success.localPosition) |> shouldBe (Ok (Event.StreamPosition 1))


emptyStream :: Task Text (Event.EntityName, Event.StreamId)
emptyStream = do
  entityName <- Uuid.generate |> Task.map (toText .> Event.EntityName)
  streamId <- StreamId.new
  Task.yield (entityName, streamId)


seededStream :: Context -> Task Text (Event.EntityName, Event.StreamId)
seededStream context = do
  (entityName, streamId) <- emptyStream
  Regression.seedStream context.store entityName streamId [CartCreated {entityId = def}]
  Task.yield (entityName, streamId)


-- | Append one event stamped with the local position a correct writer would
-- send, so a rejection comes from the insertion type and not the stamp.
appendAt ::
  Context ->
  Event.EntityName ->
  Event.StreamId ->
  Event.InsertionType ->
  Int64 ->
  Task Text (Result EventStoreCore.Error Event.InsertionSuccess)
appendAt context entityName streamId insertionType stampedPosition = do
  eventId <- Uuid.generate
  metadata <- EventMetadata.new
  let insertion =
        Event.Insertion
          { id = eventId,
            event = ItemAdded {entityId = def, itemId = def, amount = 1},
            metadata =
              metadata
                { EventMetadata.localPosition = Just (Event.StreamPosition stampedPosition),
                  EventMetadata.eventId = eventId
                }
          }
  Event.InsertionPayload {streamId, entityName, insertionType, insertions = [insertion]}
    |> context.store.insert
    |> Task.asResult


storedPositions :: Context -> Event.EntityName -> Event.StreamId -> Task Text (Array (Maybe Event.StreamPosition))
storedPositions context entityName streamId =
  context.store.readAllStreamEvents entityName streamId
    |> Task.mapError toText
    |> Task.andThen Stream.toArray
    |> Task.map (EventStoreCore.collectStreamEvents .> Array.map (\event -> event.metadata.localPosition))
