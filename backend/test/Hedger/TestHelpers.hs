module Hedger.TestHelpers (
    configuration,
    loadedStore,
    withTemporaryJournal,
    withTemporaryDirectory,
    getJson,
    postJson,
    sumQuantities,
    lastEntryDay,
    fixedToday,
) where

import Control.Exception (bracket)
import Data.Aeson (Value, decode)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Decimal (Decimal)
import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, fromGregorian)
import Network.HTTP.Types (hContentType, methodGet, methodPost)
import Network.Wai qualified as Wai
import Network.Wai.Test (
    SRequest (..),
    SResponse (..),
    defaultRequest,
    request,
    runSession,
    setPath,
    srequest,
 )
import System.Directory qualified as Directory
import System.IO (hClose, openTempFile)
import Test.Tasty.HUnit (assertBool)

import Hedger.Config (Config, mkConfig, mkPort)
import Hedger.Domain.Investment (
    AssetClass (Equity),
    AssetClassMapping (..),
    AssetClassMappings,
    emptyAssetClassMappings,
    emptyInvestmentMappings,
    mkAssetAccount,
    mkAssetClassMappings,
 )
import Hedger.Domain.NetWorth (BreakdownItem (..))
import Hedger.Domain.Period (mkMonthOfYear)
import Hedger.Domain.Snapshot (Snapshot, asOf)
import Hedger.Infrastructure.SnapshotStore (SnapshotStore, newSnapshotStore, reloadSnapshot)

configuration :: Config
configuration =
    either (error . Text.unpack) id $
        mkConfig
            "test/fixtures/shared.journal"
            "127.0.0.1"
            (either (error . Text.unpack) id (mkPort 8080))
            "INR"
            (maybe (error "invalid fiscal month") id (mkMonthOfYear 4))
            emptyInvestmentMappings
            configuredAssetClasses

configuredAssetClasses :: AssetClassMappings
configuredAssetClasses =
    either
        (const emptyAssetClassMappings)
        id
        ( mkAssetClassMappings
            [ AssetClassMapping
                Equity
                (either (error . show) id (mkAssetAccount "assets:investments") :| [])
                Nothing
            ]
        )

loadedStore :: IO SnapshotStore
loadedStore = do
    store <- newSnapshotStore "test/fixtures/shared.journal"
    result <- reloadSnapshot store
    assertBool "snapshot load failed" (isRight result)
    pure store

withTemporaryJournal :: (Text -> IO a) -> IO a
withTemporaryJournal action = do
    temporaryDirectory <- Directory.getTemporaryDirectory
    bracket
        (openTempFile temporaryDirectory "hedger-test-XXXXXX.journal")
        ( \(path, _) -> do
            exists <- Directory.doesFileExist path
            if exists then Directory.removeFile path else pure ()
        )
        ( \(path, handle) -> do
            hClose handle
            contents <- ByteString.readFile "test/fixtures/shared.journal"
            ByteString.writeFile path contents
            action (Text.pack path)
        )

{- | Uniquely named, so that suites running at the same time cannot delete each
other's files.
-}
withTemporaryDirectory :: String -> (FilePath -> IO a) -> IO a
withTemporaryDirectory label = bracket acquire Directory.removeDirectoryRecursive
  where
    acquire = do
        base <- Directory.getTemporaryDirectory
        (directory, handle) <- openTempFile base label
        hClose handle
        Directory.removeFile directory
        Directory.createDirectory directory
        pure directory

getJson :: ByteString.ByteString -> Wai.Application -> IO (Maybe Value, SResponse)
getJson path app = do
    response <-
        runSession
            (request (setPath defaultRequest{Wai.requestMethod = methodGet} path))
            app
    pure (decode response.simpleBody, response)

postJson ::
    ByteString.ByteString ->
    LazyByteString.ByteString ->
    Wai.Application ->
    IO (Maybe Value, SResponse)
postJson path body app = do
    let requestValue =
            (setPath defaultRequest path)
                { Wai.requestMethod = methodPost
                , Wai.requestHeaders = [(hContentType, "application/json")]
                }
    response <- runSession (srequest (SRequest requestValue body)) app
    pure (decode response.simpleBody, response)

{- | The summed magnitude of a depth-collapsed breakdown, used by the
conservation properties to check that regrouping by display depth does not
change the total.
-}
sumQuantities :: [BreakdownItem] -> Decimal
sumQuantities = sum . fmap (.quantity)

-- | The as-of day once every entry of the ledger lies in the past.
lastEntryDay :: Snapshot -> Day
lastEntryDay = asOf (fromGregorian 9999 12 31)

fixedToday :: IO Day
fixedToday = pure (fromGregorian 2026 12 24)
