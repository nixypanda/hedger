module Hedger.Application.EventsSpec (
    eventsSpec,
) where

import Data.ByteString qualified as ByteString
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (isJust)
import Data.Text qualified as Text
import Data.Time (fromGregorian)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Hedger.Application.AppM (Env (..))
import Hedger.Application.Events (
    EventState (EventRevision),
    awaitNextRevision,
    missedState,
    subscribeToRevisions,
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
    subscription <- subscribeToRevisions environment
    replacement <- ByteString.readFile "test/fixtures/investments.journal"
    ByteString.writeFile (Text.unpack path) replacement
    reloadResult <- reloadSnapshot store
    expectedRevision <-
        case reloadResult of
            Left _ -> fail "replacement snapshot load failed"
            Right snapshot -> pure snapshot.revision
    revision <- timeout 1000000 (awaitNextRevision subscription)
    assertBool "subscription should not remain blocked" (isJust revision)
    assertEqual "" (Just expectedRevision) revision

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
