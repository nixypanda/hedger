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
) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)

import Hedger.Application.AppM (Env (..))
import Hedger.Domain.Snapshot (Snapshot (..))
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

data StateSubscription
    = StateSubscription SnapshotStore (IORef Int)

data EventState
    = EventRevision Text
    | EventStale Text
    | EventUnavailable
    deriving stock (Eq, Show)

{- | Identifies a published state to a client that may later resume from it.
Identifiers derive from the journal's content rather than the generation counter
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
    seen <- newIORef generation
    let state = eventState published
        current = eventStateId state
        resumption
            | maybe True (== current) lastSeen = UpToDate current
            | otherwise = Missed state
    pure (StateSubscription environment.snapshotStore seen, resumption)

awaitNextState :: StateSubscription -> IO EventState
awaitNextState (StateSubscription store seen) = do
    lastSeen <- readIORef seen
    (generation, published) <- awaitStateChange store lastSeen
    writeIORef seen generation
    pure (eventState published)

eventState :: SnapshotStoreRead -> EventState
eventState published =
    case published of
        SnapshotFresh snapshot -> EventRevision snapshot.revision
        SnapshotStale snapshot _ -> EventStale snapshot.revision
        SnapshotLoadFailed _ -> EventUnavailable
        SnapshotNotLoaded -> EventUnavailable
