module Hedger.Application.AnalyticsSpec (
    analyticsSpec,
) where

import Control.Monad.IO.Class (liftIO)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Hedgehog (Gen, Property, annotateShow, cover, evalEither, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.Hedgehog (testProperty)

import Hedger.Application.Analytics (
    AnalyticsRequest (..),
    CashflowReport (..),
    Granularity (..),
    Kpi (..),
    NetWorthReport (..),
    cashflow,
    netWorth,
 )
import Hedger.Application.AppM (Env (..), runAppM)
import Hedger.Application.PageRequest (maximumPageLimit)
import Hedger.Application.TransactionQuery (TransactionPageRequest (..))
import Hedger.Application.Transactions (TransactionList (..), transactionList)
import Hedger.Domain.Account (DisplayDepth (..))
import Hedger.Domain.NetWorth (TimelinePoint (..))
import Hedger.Domain.Period (atIndex, lastMaybe)
import Hedger.Infrastructure.SnapshotStore (newSnapshotStore, reloadSnapshot)
import Hedger.TestHelpers (configuration, fixedToday, loadedStore, withTemporaryJournal)

analyticsSpec :: TestTree
analyticsSpec =
    withResource (fmap environmentFor loadedStore) (const (pure ())) $ \environment ->
        testGroup
            "analytics"
            [ testProperty
                "a query selects as many transactions on a dashboard as on the transactions page"
                (queriesAgreeAcrossScreens environment)
            , testCase "a query that matches nothing has no periods" (nothingPosted environment)
            , testCase "the cards show the selected period" (cardsShowSelection environment)
            , testCase "a card names what it leaves out" cardsNameMissing
            ]
  where
    environmentFor store =
        Env{config = configuration, snapshotStore = store, ledgerId = "default", today = fixedToday}

queriesAgreeAcrossScreens :: IO Env -> Property
queriesAgreeAcrossScreens getEnvironment =
    property $ do
        query <- forAll genQuery
        environment <- liftIO getEnvironment
        listed <- evalEither =<< liftIO (runAppM environment (transactionList (listRequest query)))
        report <- evalEither =<< liftIO (runAppM environment (cashflow (cashflowRequest query)))
        let selected = length listed.transactions
        annotateShow (selected, report.totalCount)
        cover 30 "selects some but not all" (selected > 0 && selected < report.totalCount)
        cover 10 "uses an account type" ("type:" `Text.isInfixOf` query)
        report.filteredCount === selected
  where
    listRequest query =
        TransactionPageRequest{query = Just query, limit = maximumPageLimit, cursor = Nothing}
    cashflowRequest query = analyticsRequest (Just query) Monthly Nothing

nothingPosted :: IO Env -> Assertion
nothingPosted getEnvironment = do
    environment <- getEnvironment
    sequence_
        [ do
            worth <- requireRight =<< runAppM environment (netWorth request)
            flows <- requireRight =<< runAppM environment (cashflow request)
            assertEqual "net worth periods" 0 (length worth.timeline)
            assertEqual "cashflow periods" 0 (length flows.timeline)
            assertEqual "net worth" 0 worth.netWorthKpi.value
        | granularity <- [Monthly, Yearly]
        , let request =
                analyticsRequest (Just "desc:nothing-has-this-name") granularity Nothing
        ]

cardsShowSelection :: IO Env -> Assertion
cardsShowSelection getEnvironment = do
    environment <- getEnvironment
    latest <-
        requireRight
            =<< runAppM environment (netWorth (analyticsRequest Nothing Monthly Nothing))
    let points = latest.timeline
    earlier <- maybe (assertFailure "no earlier period") pure (atIndex (length points - 2) points)
    selected <-
        requireRight
            =<< runAppM
                environment
                (netWorth (analyticsRequest Nothing Monthly (Just earlier.period)))
    assertEqual "latest" (Just latest.netWorthKpi.value) ((.net) <$> lastMaybe points)
    assertEqual
        "selected"
        (earlier.net, earlier.positive, earlier.negative)
        ( selected.netWorthKpi.value
        , selected.assetsKpi.value
        , selected.liabilitiesKpi.value
        )
    assertBool "the two differ" (selected.netWorthKpi.value /= latest.netWorthKpi.value)

cardsNameMissing :: Assertion
cardsNameMissing =
    withTemporaryJournal $ \path -> do
        Text.writeFile (Text.unpack path) unpricedLater
        store <- newSnapshotStore path
        _ <- reloadSnapshot store
        let environment =
                Env
                    { config = configuration
                    , snapshotStore = store
                    , ledgerId = "default"
                    , today = fixedToday
                    }
            cardsIn period =
                requireRight
                    =<< runAppM environment (netWorth (analyticsRequest Nothing Monthly period))
        latest <- cardsIn Nothing
        complete <- cardsIn (Just "2025-02")
        assertEqual "net worth" (Set.singleton "ACME") latest.netWorthKpi.missing
        assertEqual "assets" (Set.singleton "ACME") latest.assetsKpi.missing
        assertEqual "liabilities" Set.empty latest.liabilitiesKpi.missing
        assertEqual "partial sum" 150 latest.assetsKpi.value
        assertEqual "no change from a partial sum" Nothing latest.assetsKpi.absoluteChange
        assertEqual "earlier period" Set.empty complete.assetsKpi.missing
        assertEqual "earlier change" (Just 50) complete.assetsKpi.absoluteChange

unpricedLater :: Text
unpricedLater =
    Text.unlines
        [ "2025-01-01 open"
        , "    assets:bank   100 INR"
        , "    equity:opening"
        , "2025-02-01 pay"
        , "    assets:bank   50 INR"
        , "    income:job"
        , "2025-03-01 gift"
        , "    assets:investments   10 ACME"
        , "    equity:gift"
        ]

requireRight :: (Show problem) => Either problem value -> IO value
requireRight = either (assertFailure . show) pure

analyticsRequest :: Maybe Text -> Granularity -> Maybe Text -> AnalyticsRequest
analyticsRequest query granularity period =
    AnalyticsRequest
        { query
        , granularity
        , displayCommodity = Nothing
        , positivePeriod = period
        , negativePeriod = period
        , positiveDepth = Depth1
        , negativeDepth = Depth1
        }

genQuery :: Gen Text
genQuery = Text.unwords <$> Gen.list (Range.linear 1 3) genTerm

genTerm :: Gen Text
genTerm = do
    negation <- Gen.element ["", "not:"]
    term <-
        Gen.choice
            [ ("type:" <>) <$> Gen.element ["a", "c", "l", "r", "x", "e", "al", "rx"]
            , ("acct:" <>) <$> Gen.element ["cash", "expenses", "liabilities", "investments"]
            , ("cur:" <>) <$> Gen.element ["INR", "USD", "AAPL"]
            , Gen.element ["date:2023", "date:2024", "amt:>5000", "desc:salary"]
            ]
    pure (negation <> term)
