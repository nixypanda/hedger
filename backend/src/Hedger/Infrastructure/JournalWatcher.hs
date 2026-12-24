{- | Automatic journal reloading.

The watcher listens for filesystem events (via @fsnotify@: FSEvents on macOS,
inotify on Linux) on every file that made up the current snapshot — the root
journal plus any files it @include@s — and asks the 'SnapshotStore' to reload
when one of them changes. While a journal directory is absent, it checks for
that directory so the ledger can recover when it is provisioned.

Four cases need care and are handled here:

  * Editors often save atomically (write a temporary file, then rename over the
    original). The membership check is on the final path, and any event that
    replaces a watched file wakes the reloader.

  * @include@ sets grow and shrink between reloads. After every reload the watch
    set is re-derived from the fresh snapshot and the watched directories are
    reconciled, so newly included files start being watched and removed ones
    stop.

  * A new file can match an @include@ pattern, and a load can fail because of an
    included file that no snapshot lists. So the watch set also covers every file and
    include pattern the journal refers to, existing or not.

  * A single save can emit several events. A short debounce coalesces a burst
    into one reload.

@fsnotify@ watches directories, not individual files, so we watch each distinct
parent directory and filter events down to the journal files and the files that match
an include pattern. On macOS the number of watches is
bounded: it limits the event streams of a whole process, so one ledger spread over
many directories would otherwise silence all of them.

A directory that could not be watched is tried again after a while, together with the
reload that its missed events may have asked for.
-}
module Hedger.Infrastructure.JournalWatcher (
    WatchState (..),
    guardReloaderStep,
    watchTargets,
    withJournalWatcher,
    withJournalWatcherNamed,
    WatchScope (..),
    watchPlan,
) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.Async (race)
import Control.Concurrent.STM (TVar, atomically, check, newTVarIO, readTVar, writeTVar)
import Control.Exception (
    SomeAsyncException,
    SomeException,
    displayException,
    finally,
    fromException,
    throwIO,
    try,
    uninterruptibleMask_,
 )
import Control.Monad (void, when)
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Traversable (for)
import System.Directory qualified as Directory
import System.FSNotify (
    Event,
    EventIsDirectory (..),
    WatchManager,
    eventIsDirectory,
    eventPath,
    watchDir,
    watchTree,
    withManager,
 )
import System.FilePath (
    dropTrailingPathSeparator,
    joinPath,
    splitDirectories,
    takeDirectory,
 )
import System.Info qualified

import Hedger.Domain.Snapshot (Snapshot (..))
import Hedger.Infrastructure.JournalIncludes (
    IncludeGlob (..),
    JournalSources (..),
    journalSources,
    matchesGlob,
    spansDirectories,
 )
import Hedger.Infrastructure.SnapshotStore (
    SnapshotLoadError (..),
    SnapshotStore,
    currentGeneration,
    readCurrentSnapshot,
    readLastReloadError,
    reloadSnapshot,
    snapshotJournalPath,
 )

import Hledger.Data.Types qualified as Hledger

data WatchState = WatchState
    { watchedDirs :: IORef (Map (FilePath, WatchScope) (IO ()))
    , watchTargets :: IORef JournalSources
    }

data WatchScope = DirectoryOnly | WholeTree
    deriving stock (Eq, Ord, Show)

{- | FSEvents opens a stream per watch. Elsewhere one watch costs little, while a
whole tree costs as much as every directory in it.
-}
maximumWatches :: Int
maximumWatches
    | System.Info.os == "darwin" = 32
    | otherwise = maxBound

retryMicroseconds :: Int
retryMicroseconds = 10_000_000

-- | Whether every directory that should be watched is.
data WatchCoverage = Watching | Incomplete
    deriving stock (Eq, Show)

{- | How long to wait after the first event of a burst before reloading, so a
single save that emits several events triggers just one reload.
-}
debounceMicroseconds :: Int
debounceMicroseconds = 100_000

withJournalWatcher :: SnapshotStore -> IO a -> IO a
withJournalWatcher store action =
    withJournalWatcherNamed (snapshotJournalPath store) store action

withJournalWatcherNamed :: Text -> SnapshotStore -> IO a -> IO a
withJournalWatcherNamed label store action =
    withManager $ \manager -> do
        watchedDirs' <- newIORef Map.empty
        watchTargets' <- newIORef mempty
        let ws = WatchState watchedDirs' watchTargets'
        wakeReloader <- newTVarIO False
        let requestReload = atomically (writeTVar wakeReloader True)
        coverage <- guarded (reconcileWatches manager store ws requestReload)
        reloader <- forkIO (runReloader label store manager ws requestReload wakeReloader coverage)
        action `finally` killThread reloader

{- | Runs 'reloadCycle' forever, guarding each iteration so a synchronous
exception (e.g. a watched path vanishing mid-reconcile during an atomic-rename
storm) is logged and the loop keeps going instead of the reloader thread dying
silently.
-}
runReloader ::
    Text ->
    SnapshotStore ->
    WatchManager ->
    WatchState ->
    IO () ->
    TVar Bool ->
    WatchCoverage ->
    IO ()
runReloader label store manager ws requestReload wakeReloader = go
  where
    go coverage =
        guarded (reloadCycle label store manager ws requestReload wakeReloader coverage) >>= go

reloadCycle ::
    Text ->
    SnapshotStore ->
    WatchManager ->
    WatchState ->
    IO () ->
    TVar Bool ->
    WatchCoverage ->
    IO WatchCoverage
reloadCycle label store manager ws requestReload wakeReloader coverage = do
    waitForReload store wakeReloader coverage
    threadDelay debounceMicroseconds
    -- Clear the flag so events coalesced during the debounce window are
    -- covered by the reload below; any that arrive afterwards set it again
    -- and drive a fresh cycle, so no change is missed.
    atomically (writeTVar wakeReloader False)
    before <- currentGeneration store
    result <- reloadSnapshot store
    after <- currentGeneration store
    when (after /= before) $
        Text.putStrLn ("Ledger " <> label <> ": " <> reloadMessage result)
    reconcileWatches manager store ws requestReload

waitForReload :: SnapshotStore -> TVar Bool -> WatchCoverage -> IO ()
waitForReload store wakeReloader coverage = do
    let parent = takeDirectory (Text.unpack (snapshotJournalPath store))
        awaitWake = atomically (readTVar wakeReloader >>= check)
        awaitEvent =
            case coverage of
                Watching -> awaitWake
                Incomplete -> void (race awaitWake (threadDelay retryMicroseconds))
    parentExists <- Directory.doesDirectoryExist parent
    if parentExists
        then awaitEvent
        else void (race awaitEvent (waitForDirectory parent))

waitForDirectory :: FilePath -> IO ()
waitForDirectory parent = do
    exists <- Directory.doesDirectoryExist parent
    if exists
        then pure ()
        else threadDelay 1_000_000 >> waitForDirectory parent

{- | Runs an action, catching and logging a synchronous exception so the
caller (the reloader's @forever@ loop) can continue instead of dying.
Asynchronous exceptions — notably the @ThreadKilled@ that 'withJournalWatcher'
delivers via @killThread@ to stop the watcher — are rethrown untouched so the
reloader thread stays killable.
-}
guardReloaderStep :: IO () -> IO ()
guardReloaderStep action = void (guarded (Watching <$ action))

-- | A step that failed may have left directories unwatched.
guarded :: IO WatchCoverage -> IO WatchCoverage
guarded action = do
    outcome <- try action
    case outcome of
        Right coverage -> pure coverage
        Left exception
            | isAsynchronous exception -> throwIO exception
            | otherwise ->
                Incomplete
                    <$ Text.putStrLn
                        ( "Journal watcher reconcile failed; retrying: "
                            <> Text.pack (displayException exception)
                        )

isAsynchronous :: SomeException -> Bool
isAsynchronous exception =
    case fromException exception :: Maybe SomeAsyncException of
        Just _ -> True
        Nothing -> False

reloadMessage :: Either SnapshotLoadError Snapshot -> Text
reloadMessage result =
    case result of
        Right snapshot ->
            "Reloaded journal after a file change (revision "
                <> snapshot.revision
                <> ")."
        Left (JournalReadFailed problem) ->
            "Journal reload after a file change failed; keeping the previous snapshot: " <> problem

{- | Stopping a watch waits for its event thread, and a stop cut short there leaves a
watch whose next stop, on shutdown, never returns. So each stop and start is not to be
interrupted. The rest is, since looking at a directory can hang.
-}
reconcileWatches :: WatchManager -> SnapshotStore -> WatchState -> IO () -> IO WatchCoverage
reconcileWatches manager store ws requestReload = do
    sources <- watchedSources store
    plans <- traverse watchDirectoryFor (Set.toList sources.files)
    let missingDirs = concatMap snd plans
        missingParents = [parent | (parent, missing) <- plans, not (null missing)]
        (trees, flat) = Set.partition spansDirectories sources.globs
        desired =
            watchPlan
                maximumWatches
                (Set.fromList (fst <$> plans) <> Set.map (.base) flat)
                (Set.map (.base) trees)
    writeIORef
        ws.watchTargets
        sources{files = sources.files <> Set.fromList (missingDirs <> missingParents)}
    existing <- readIORef ws.watchedDirs
    let toStop = Map.withoutKeys existing desired
        toStart = Set.difference desired (Map.keysSet existing)
        start scope =
            case scope of
                DirectoryOnly -> watchDir
                WholeTree -> watchTree
    for_ (Map.toList toStop) $ \(target, stop) -> uninterruptibleMask_ $ do
        modifyIORef' ws.watchedDirs (Map.delete target)
        stop
    -- One directory that cannot be watched must not keep the others unwatched.
    started <- for (Set.toList toStart) $ \target@(dir, scope) ->
        guarded . uninterruptibleMask_ $ do
            stop <- start scope manager dir (const True) (handleEvent ws requestReload)
            Watching <$ modifyIORef' ws.watchedDirs (Map.insert target stop)
    -- Between the reload and watch installation, the missing or broken file can be
    -- repaired and a new file can start to match a pattern. Recheck once after
    -- changing directories, so that neither can be lost. The same sources need the
    -- same directories, so the recheck does not repeat.
    when (not (Set.null toStart)) $ do
        failing <- isJust <$> readLastReloadError store
        rootExists <- Directory.doesFileExist (Text.unpack (snapshotJournalPath store))
        referenced <- watchedSources store
        when (rootExists && (failing || referenced /= sources)) requestReload
    pure (if Incomplete `elem` started then Incomplete else Watching)

{- | At most @limit@ watches covering these directories and trees. When there are
too many, all of them are widened to the deepest common level that fits, though never
to the whole file system.
-}
watchPlan :: Int -> Set FilePath -> Set FilePath -> Set (FilePath, WatchScope)
watchPlan limit directories trees =
    fromMaybe widest (List.find ((<= limit) . Set.size) (exact : widened))
  where
    exact = withoutCovered (tagged DirectoryOnly directories <> tagged WholeTree trees)
    tagged scope = Set.map (,scope)
    depth = length . splitDirectories
    deepest = maximum (0 : fmap (depth . fst) (Set.toList exact))
    widened =
        [ withoutCovered (Set.map (widenTo level) exact)
        | level <- [deepest - 1, deepest - 2 .. 2]
        ]
    widest = List.foldl' (const id) exact widened
    widenTo level (path, scope)
        | depth path > level = (joinPath (take level (splitDirectories path)), WholeTree)
        | otherwise = (path, scope)

withoutCovered :: Set (FilePath, WatchScope) -> Set (FilePath, WatchScope)
withoutCovered targets = Set.filter (not . covered) targets
  where
    treeRoots = Set.map fst (Set.filter ((== WholeTree) . snd) targets)
    covered (path, scope) =
        any (`Set.member` treeRoots) (ancestors path)
            || (scope == DirectoryOnly && path `Set.member` treeRoots)
    ancestors path =
        let parent = takeDirectory path
         in if parent == path then [] else parent : ancestors parent

-- A missing journal may sit below a directory that has not been created yet.
-- Watch the nearest existing ancestor and wake when each missing directory
-- appears, then reconcile down toward the journal.
watchDirectoryFor :: FilePath -> IO (FilePath, [FilePath])
watchDirectoryFor file = go (takeDirectory file) []
  where
    go candidate missing = do
        exists <- Directory.doesDirectoryExist candidate
        if exists
            then pure (candidate, missing)
            else go (takeDirectory candidate) (candidate : missing)

handleEvent :: WatchState -> IO () -> Event -> IO ()
handleEvent ws requestReload event = do
    watched <- readIORef ws.watchTargets
    -- On macOS the path of a directory event ends in a separator.
    let path = dropTrailingPathSeparator (eventPath event)
        -- A directory can arrive with its files already inside, and then only
        -- the directory itself is reported.
        flaggedDirectory = eventIsDirectory event == IsDirectory
        belowGlob = any ((path `isBelow`) . (.base)) watched.globs
    -- A symbolic link to a directory is reported as a file.
    isDirectory <-
        if flaggedDirectory || not belowGlob
            then pure flaggedDirectory
            else Directory.doesDirectoryExist path
    let concerns glob = (isDirectory && path `isBelow` glob.base) || matchesGlob glob path
    when (path `Set.member` watched.files || any concerns watched.globs) requestReload
  where
    isBelow inner outer = splitDirectories outer `List.isPrefixOf` splitDirectories inner

watchTargets :: SnapshotStore -> IO [FilePath]
watchTargets store = Set.toList . (.files) <$> watchedSources store

{- | The root path is always included so a journal that currently fails to parse
is still watched and picked up once it parses again. The snapshot lists only the
files it was read from, so the journal is also searched for the files and patterns
it refers to.
-}
watchedSources :: SnapshotStore -> IO JournalSources
watchedSources store = do
    snapshot <- readCurrentSnapshot store
    let root = Text.unpack (snapshotJournalPath store)
        included = maybe [] (fmap fst . (.jfiles) . (.journal)) snapshot
    loaded <- traverse canonicalize (root : included)
    referenced <- journalSources root
    pure (referenced <> mempty{files = Set.fromList loaded})

{- | Resolve to a canonical path so event paths (which the OS reports resolved)
compare equal to our target set even when the journal lives under a symlink.
-}
canonicalize :: FilePath -> IO FilePath
canonicalize = Directory.canonicalizePath
