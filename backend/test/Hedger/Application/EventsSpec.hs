module Hedger.Application.EventsSpec (
    eventsSpec,
) where

import Data.ByteString qualified as ByteString
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text qualified as Text
import Data.Time (fromGregorian)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Hedger.Application.AppM (Env (..))
import Hedger.Application.Events (
    EventState (EventRevision),
    awaitNextState,
    missedState,
    subscribeToStates,
 )
import Hedger.Domain.Snapshot (Snapshot (..))
import Hedger.Infrastructure.SnapshotStore (newSnapshotStore, reloadSnapshot)
import Hedger.TestHelpers (configuration, fixedToday, withTemporaryJournal)

eventsSpec :: TestTree
eventsSpec =
    testGroup
        "application events"
        [ testCase "emits the next revision published after subscribing" emitsNextRevision
        , testCase "announces an entry whose day has come" announcesNewDay
        ]

emitsNextRevision :: IO ()
emitsNextRevision = withTemporaryJournal $ \path -> do
    store <- newSnapshotStore path
    _ <- reloadSnapshot store
    let environment =
            Env
                { config = configuration
                , snapshotStore = store
                , ledgerId = "default"
                , today = fixedToday
                }
    (subscription, _) <- subscribeToStates environment Nothing
    replacement <- ByteString.readFile "test/fixtures/investments.journal"
    ByteString.writeFile (Text.unpack path) replacement
    reloadResult <- reloadSnapshot store
    expectedRevision <-
        case reloadResult of
            Left _ -> fail "replacement snapshot load failed"
            Right snapshot -> pure snapshot.revision
    state <- awaitNextState 1000000 subscription
    assertEqual "" (Just (EventRevision expectedRevision)) (withoutDay <$> state)
  where
    withoutDay = \case
        EventRevision revision -> EventRevision (Text.takeWhile (/= '@') revision)
        other -> other

announcesNewDay :: IO ()
announcesNewDay = withTemporaryJournal $ \path -> do
    ByteString.writeFile
        (Text.unpack path)
        "2024-05-01 rent\n  a  1 INR\n  b\n\n2024-05-09 rent\n  a  1 INR\n  b\n"
    store <- newSnapshotStore path
    loaded <- either (fail . show) pure =<< reloadSnapshot store
    clock <- newIORef (fromGregorian 2024 5 8)
    let environment =
            Env
                { config = configuration
                , snapshotStore = store
                , ledgerId = "default"
                , today = readIORef clock
                }
    (subscription, _) <- subscribeToStates environment Nothing
    before <- missedState subscription
    writeIORef clock (fromGregorian 2024 5 9)
    after <- missedState subscription
    again <- missedState subscription
    assertEqual
        "announced once, on the day"
        [Nothing, Just (EventRevision (loaded.revision <> "@2024-05-09")), Nothing]
        [before, after, again]
