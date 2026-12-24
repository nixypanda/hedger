module Hedger.Application.Events (
    StateSubscription,
    EventState (..),
    EventStateId (..),
    eventStateId,
    Resumption (..),
    subscribeToStates,
    awaitNextState,
    missedState,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Time (Day)

import Hedger.Application.AppM (Env (..), publishedRevision)
import Hedger.Domain.Snapshot (asOf)
import Hedger.Infrastructure.SnapshotStore (
    SnapshotStoreRead (..),
    awaitStateChange,
    readGeneration,
 )

data StateSubscription = StateSubscription
    { environment :: Env
    , seenGeneration :: IORef Int
    , seenState :: IORef EventStateId
    }

data EventState
    = EventRevision Text
    | EventStale Text
    | EventUnavailable
    deriving stock (Eq, Show)

{- | Identifies a published state to a client that may later resume from it.
Identifiers derive from the journal's content and as-of day rather than the generation counter
because the counter restarts with the server.
-}
newtype EventStateId = EventStateId Text
    deriving stock (Eq, Show)

eventStateId :: EventState -> EventStateId
eventStateId state =
    EventStateId $
        case state of
            EventRevision revision -> "revision:" <> revision
            EventStale revision -> "stale:" <> revision
            EventUnavailable -> "unavailable"

-- | What a new subscriber should be told about the state it starts from.
data Resumption
    = -- | It has missed nothing that is known about.
      UpToDate EventStateId
    | -- | The state changed since the one it last saw.
      Missed EventState

{- | Subscribe to the states published from now on. A client without a last seen
identifier is connecting for the first time and loads its own data, so the
current state is not announced to it.
-}
subscribeToStates :: Env -> Maybe EventStateId -> IO (StateSubscription, Resumption)
subscribeToStates environment lastSeen = do
    (generation, published) <- readGeneration environment.snapshotStore
    today <- environment.today
    let state = eventState today published
        current = eventStateId state
        resumption
            | maybe True (== current) lastSeen = UpToDate current
            | otherwise = Missed state
    seenGeneration <- newIORef generation
    seenState <- newIORef current
    pure (StateSubscription{environment, seenGeneration, seenState}, resumption)

{- | The next state, or nothing if none came within so many microseconds. The wait
records nothing: it can be cut short after it saw a change, and a change recorded
but not returned would never be announced.
-}
awaitNextState :: Int -> StateSubscription -> IO (Maybe EventState)
awaitNextState patience subscription = do
    lastSeen <- readIORef subscription.seenGeneration
    _ <-
        race
            (awaitStateChange subscription.environment.snapshotStore lastSeen)
            (threadDelay patience)
    missedState subscription

{- | The state, if one was published since the last call or if it changed without
that. A new day does the latter when it makes an entry dated ahead current, and
nothing signals it.
-}
missedState :: StateSubscription -> IO (Maybe EventState)
missedState subscription = do
    (generation, published) <- readGeneration subscription.environment.snapshotStore
    lastSeen <- readIORef subscription.seenGeneration
    announced <- readIORef subscription.seenState
    state <- currentState subscription published
    if generation == lastSeen && eventStateId state == announced
        then pure Nothing
        else do
            writeIORef subscription.seenGeneration generation
            writeIORef subscription.seenState (eventStateId state)
            pure (Just state)

currentState :: StateSubscription -> SnapshotStoreRead -> IO EventState
currentState subscription published = do
    today <- subscription.environment.today
    pure (eventState today published)

eventState :: Day -> SnapshotStoreRead -> EventState
eventState today published =
    case published of
        SnapshotFresh snapshot -> EventRevision (revisionOf snapshot)
        SnapshotStale snapshot _ -> EventStale (revisionOf snapshot)
        SnapshotLoadFailed _ -> EventUnavailable
        SnapshotNotLoaded -> EventUnavailable
  where
    revisionOf snapshot = publishedRevision (asOf today snapshot) snapshot
