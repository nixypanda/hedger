module Hedger.Application.Events (
    RevisionSubscription,
    subscribeToRevisions,
    awaitNextRevision,
    StateSubscription,
    EventState (..),
    EventStateId (..),
    eventStateId,
    Resumption (..),
    subscribeToStates,
    awaitNextState,
    missedState,
) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Time (Day)

import Hedger.Application.AppM (Env (..), publishedRevision)
import Hedger.Domain.Snapshot (asOf)
import Hedger.Infrastructure.SnapshotStore (
    SnapshotStore,
    SnapshotStoreRead (..),
    awaitRevisionChange,
    awaitStateChange,
    currentRevision,
    readGeneration,
 )

data RevisionSubscription
    = RevisionSubscription SnapshotStore (IORef Text)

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

subscribeToRevisions :: Env -> IO RevisionSubscription
subscribeToRevisions environment = do
    seen <- newIORef =<< currentRevision environment.snapshotStore
    pure (RevisionSubscription environment.snapshotStore seen)

awaitNextRevision :: RevisionSubscription -> IO Text
awaitNextRevision (RevisionSubscription store seen) = do
    lastSeen <- readIORef seen
    revision <- awaitRevisionChange store lastSeen
    writeIORef seen revision
    pure revision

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

awaitNextState :: StateSubscription -> IO EventState
awaitNextState subscription = do
    lastSeen <- readIORef subscription.seenGeneration
    (generation, published) <- awaitStateChange subscription.environment.snapshotStore lastSeen
    writeIORef subscription.seenGeneration generation
    state <- currentState subscription published
    writeIORef subscription.seenState (eventStateId state)
    pure state

{- | The state, if it changed without the store publishing one. A new day does
that when it makes an entry dated ahead current, and nothing signals it.
-}
missedState :: StateSubscription -> IO (Maybe EventState)
missedState subscription = do
    (generation, published) <- readGeneration subscription.environment.snapshotStore
    awaited <- readIORef subscription.seenGeneration
    announced <- readIORef subscription.seenState
    state <- currentState subscription published
    if generation /= awaited || eventStateId state == announced
        then pure Nothing
        else do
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
