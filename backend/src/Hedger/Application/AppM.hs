module Hedger.Application.AppM (
    AppM,
    Env (..),
    SnapshotFreshness (..),
    SnapshotContext (..),
    runAppM,
    requireSnapshot,
    publishedRevision,
) where

import Control.Exception (SomeAsyncException, evaluate, fromException, throwIO, try)
import Control.Monad.Except (ExceptT, MonadError (throwError), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, asks, runReaderT)
import Data.Text (Text)
import Data.Time (Day)

import Hedger.Config (Config (..))
import Hedger.Domain.Error (AppError (InternalError, JournalUnavailable))
import Hedger.Domain.Period (dayKey)
import Hedger.Domain.Snapshot (Snapshot (..), asOf)
import Hedger.Infrastructure.SnapshotStore (
    SnapshotLoadError,
    SnapshotStore,
    SnapshotStoreRead (..),
    readSnapshotStore,
 )

data Env = Env
    { config :: Config
    , snapshotStore :: SnapshotStore
    , ledgerId :: Text
    , today :: IO Day
    }

type AppM = ReaderT Env (ExceptT AppError IO)

data SnapshotContext = SnapshotContext
    { snapshot :: Snapshot
    , asOfDay :: Day
    -- ^ The one day every figure of a response describes.
    , freshness :: SnapshotFreshness
    , ledgerId :: Text
    }

data SnapshotFreshness
    = Fresh
    | Stale SnapshotLoadError
    deriving stock (Eq, Show)

runAppM :: Env -> AppM value -> IO (Either AppError value)
runAppM environment action = do
    result <- try (runExceptT (runReaderT action environment) >>= evaluate)
    case result of
        Right value -> pure value
        Left e
            | isAsynchronous e -> throwIO e
            | otherwise -> pure (Left InternalError)
  where
    isAsynchronous e =
        case fromException e :: Maybe SomeAsyncException of
            Just _ -> True
            Nothing -> False

requireSnapshot :: AppM SnapshotContext
requireSnapshot = do
    store <- asks (.snapshotStore)
    ledgerId <- asks (.ledgerId)
    today <- liftIO =<< asks (.today)
    storeRead <- liftIO (readSnapshotStore store)
    case storeRead of
        SnapshotNotLoaded -> throwError JournalUnavailable
        SnapshotLoadFailed _ -> throwError JournalUnavailable
        SnapshotFresh snapshot -> pure (contextFor today ledgerId Fresh snapshot)
        SnapshotStale snapshot loadError ->
            pure (contextFor today ledgerId (Stale loadError) snapshot)
  where
    contextFor today ledgerId freshness snapshot =
        SnapshotContext{snapshot, asOfDay = asOf today snapshot, freshness, ledgerId}

{- | Identifies what the figures are derived from. The same journal gives other
figures once an entry dated ahead becomes current, so its revision alone does not.
-}
publishedRevision :: Day -> Snapshot -> Text
publishedRevision day snapshot = snapshot.revision <> "@" <> dayKey day
