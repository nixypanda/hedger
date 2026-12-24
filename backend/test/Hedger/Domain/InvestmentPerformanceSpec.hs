module Hedger.Domain.InvestmentPerformanceSpec (
    investmentsSpec,
) where

import Control.Monad.IO.Class (liftIO)
import Data.Decimal (Decimal, roundTo)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, maybeToList)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Time (Day, fromGregorian)
import Hedgehog (Gen, Property, PropertyT, failure, footnote, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.Hedgehog (testProperty)

import Hedger.Domain.Internal.InvestmentPerformance (moneyFlowsAt)
import Hedger.Domain.Investment (
    AssetAccount,
    AssetClass (Cash, Debt, Equity, Hybrid, Other, Property),
    AssetClassMapping (..),
    AssetClassMappings,
    InvestmentMapping (..),
    InvestmentMappings,
    PerformanceAccount (..),
    PerformanceRole (Fee, Interest, RealisedGain),
    emptyAssetClassMappings,
    emptyInvestmentMappings,
    mkAccountName,
    mkAssetAccount,
    mkAssetClassMappings,
    mkInvestmentMappings,
 )
import Hedger.Domain.InvestmentPerformance (
    InvestmentCompleteness (Complete),
    InvestmentPerformanceContext,
    InvestmentRow (..),
    InvestmentSummary,
    InvestmentWarning (..),
    WarningKind (..),
    firstInvestmentDay,
    prepareInvestmentPerformance,
    reportPeriods,
    summariesAtPrepared,
    summaryAtPrepared,
    summaryAttributedIncome,
    summaryCompleteness,
    summaryFees,
    summaryGainLoss,
    summaryMarketValue,
    summaryNetContribution,
    summaryPurchaseCost,
    summaryRealisedGain,
    summaryRetainedIncome,
    summaryRowsAt,
    summaryTotalProfit,
    summaryWarnings,
    summaryXirr,
 )
import Hedger.Domain.Period (Cadence (..))
import Hedger.Domain.Snapshot (Snapshot (..))
import Hedger.Domain.Xirr (CashFlow, cashFlowAmount, cashFlowDate)
import Hedger.Generators (displayCommodity, genCadence, genSnapshot)
import Hedger.Infrastructure.SnapshotStore (loadSnapshot)
import Hedger.TestHelpers (lastEntryDay, withTemporaryDirectory)

investmentsSpec :: TestTree
investmentsSpec =
    testGroup
        "investment performance"
        [ testCase
            "retained FD interest is income rather than acquisition cost or unrealised gain"
            retainedFdInterest
        , testCase
            "parent gain mapping attributes only the selected FD descendant's interest"
            descendantFdInterest
        , testCase "explicit partial disposal reduces remaining basis" partialDisposal
        , testCase
            "foreign acquisition cost uses acquisition-date FX and inherits its mapping"
            foreignAcquisitionCost
        , testCase
            "monthly FX prices provide historical cost for an uncosted foreign cash balance"
            foreignCashHistoricalCost
        , testCase
            "XIRR cash flows cancel reinvestment and transfers while retaining \
            \external income and fees"
            externalCashFlows
        , testCase
            "investment summary reports annualised XIRR instead of absolute return"
            summaryXirrAnnualised
        , testCase "an ambiguous XIRR is surfaced rather than silently swallowed" ambiguousXirr
        , testCase
            "asset-class configuration is the investment portfolio allowlist"
            assetClassAllowlist
        , testCase "settled accounts have complete empty summaries" settledAccount
        , testCase "monthly periods include months without transactions" contiguousMonthlyPeriods
        , ledgerRuleTests
        , investmentSummaryInvariantsTests
        , generatedBulkEquivalenceTests
        ]

-- | How each way of writing an entry is read, one small ledger at a time.
ledgerRuleTests :: TestTree
ledgerRuleTests =
    testGroup
        "ledger rules"
        [ testCase "units sold and bought back with a booked gain realise it" boughtBack
        , testCase "a split written as units out and in keeps the cost" replacedBySplit
        , testCase "a consolidation keeps the cost" consolidated
        , testCase "a booked gain states the cost of its own holding only" gainOfOneSale
        , testCase "interest rolled over with a deposit belongs to the new one" rolledOver
        , testCase "what no child owns has a row of its own" ownRowForTheRest
        , testCase "an opening balance without a price has no known gain" unpricedOpening
        , testCase "foreign cash without a price still pays for a holding" unpricedForeignCash
        , testCase "a holding sold short has no known cost until it is covered" soldShort
        , testCase "units bought beyond a short start at their own cost" boughtBeyondShort
        , testCase "a foreign balance recovers from an overdraft" recoveredOverdraft
        , testCase "a short has no rate of return" shortHasNoRate
        , testCase "unmapped income next to a sale is its gain" undeclaredGain
        , testCase "other income next to a sale does not state its cost" saleBesideOtherIncome
        , testCase "a declared gain account states the cost of one sale" declaredGain
        , testCase "a dividend before the opening balance keeps the rate" dividendBeforeOpening
        , testCase "brokerage paid from broker cash is the stock's" brokeragePaidFromBroker
        , testCase "a short that is partly covered has no known cost" partlyCoveredShort
        , testCase "income next to an exchange of holdings is pointed out" undeclaredExchangeGain
        , testCase "a payment without a past price is pointed out" unpricedPastPayment
        , testCase "a purchase fee stays with the holding bought" purchaseFee
        , testCase "a purchase may name the money first" moneyNamedFirst
        , testCase "a mapped write-off is a loss, not a withdrawal" writtenOff
        , testCase "an unmapped income account is pointed out" unmappedIncome
        , testCase "an entry counts from its first posting in the portfolio" datedByItsPosting
        ]

boughtBack :: IO ()
boughtBack = do
    summary <-
        summaryOfLedger
            [ "2025-01-01"
            , "  assets:investments:a    10 XYZ @ 100 INR"
            , "  assets:cash:bank"
            , "2025-02-01"
            , "  assets:investments:a   -10 XYZ @ 100 INR"
            , "  assets:investments:a    10 XYZ @ 150 INR"
            , "  income:gains:a        -500 INR"
            , "P 2025-02-01 XYZ 150 INR"
            ]
    assertEqual "realised gain" (Just 500) (summaryRealisedGain summary)
    assertEqual "cost" (Just 1500) (summaryPurchaseCost summary)
    assertEqual "unrealised gain" (Just 0) (summaryGainLoss summary)

replacedBySplit :: IO ()
replacedBySplit = replacedUnits "20 XYZ @ 75 INR" "XYZ 50 INR"

consolidated :: IO ()
consolidated = replacedUnits "5 XYZ @ 300 INR" "XYZ 200 INR"

replacedUnits :: Text.Text -> Text.Text -> IO ()
replacedUnits replacement price = do
    summary <-
        summaryOfLedger
            [ "2025-01-01"
            , "  assets:investments:a    10 XYZ @ 100 INR"
            , "  assets:cash:bank"
            , "2025-02-01"
            , "  assets:investments:a   -10 XYZ @@ 1500 INR"
            , "  assets:investments:a    " <> replacement
            , "P 2025-02-01 " <> price
            ]
    assertEqual "cost" (Just 1000) (summaryPurchaseCost summary)
    assertEqual "realised gain" (Just 0) (summaryRealisedGain summary)
    assertEqual "unrealised gain" (Just 0) (summaryGainLoss summary)

gainOfOneSale :: IO ()
gainOfOneSale = do
    context <-
        ledgerContext
            [ "2025-01-01"
            , "  assets:investments:a     4 XYZ @ 10 INR"
            , "  assets:investments:b     4 OTHER @ 10 INR"
            , "  assets:cash:bank"
            , "2025-02-01"
            , "  assets:investments:a    -2 XYZ @ 10 INR"
            , "  assets:investments:b    -2 OTHER @ 20 INR"
            , "  assets:cash:bank        80 INR"
            , "  income:gains:a         -20 INR"
            ]
    let figure read' account = read' (summaryAtPrepared context (Just account) ruleDay)
    assertEqual
        "realised gains"
        [Just 20, Just 20]
        (figure summaryRealisedGain <$> ["assets:investments:a", "assets:investments:b"])
    assertEqual
        "remaining costs"
        [Just 20, Just 20]
        (figure summaryPurchaseCost <$> ["assets:investments:a", "assets:investments:b"])

rolledOver :: IO ()
rolledOver = do
    context <-
        ledgerContext
            [ "2025-01-01"
            , "  assets:investments:fd:old   100000 INR"
            , "  assets:cash:bank"
            , "2025-02-01"
            , "  assets:investments:fd:old  -100000 INR"
            , "  assets:investments:fd:new   107000 INR"
            , "  income:interest              -7000 INR"
            ]
    let summary = summaryAtPrepared context (Just "assets:investments:fd:new") ruleDay
    assertEqual "cost" (Just 100000) (summaryPurchaseCost summary)
    assertEqual "retained income" (Just 7000) (summaryRetainedIncome summary)
    assertEqual "income" (Just 7000) (summaryAttributedIncome summary)

ownRowForTheRest :: IO ()
ownRowForTheRest = do
    context <-
        ledgerContext
            [ "2025-01-01"
            , "  assets:investments:fd:old   1000 INR"
            , "  assets:cash:bank"
            , "2025-02-01"
            , "  assets:cash:bank              50 INR"
            , "  income:interest"
            , "2025-03-01"
            , "  assets:cash:bank            1000 INR"
            , "  assets:investments:fd:old"
            ]
    let rows = summaryRowsAt context (Just "assets:investments:fd") ruleDay
    assertEqual
        "rows with their income"
        [(ChildAccount "assets:investments:fd:old", Just 0), (NotAttributed, Just 50)]
        (fmap (fmap summaryAttributedIncome) rows)
    assertEqual "no return on nothing" [Nothing] [summaryXirr row | (NotAttributed, row) <- rows]

unpricedOpening :: IO ()
unpricedOpening = do
    summary <-
        summaryOfLedger
            [ "2025-01-01"
            , "  assets:investments:a    10 XYZ"
            , "  equity:opening"
            , "2025-02-01"
            , "  assets:investments:a   -5 XYZ @ 200 INR"
            , "  assets:cash:bank"
            , "P 2025-03-01 XYZ 150 INR"
            ]
    assertEqual "market value" (Just 750) (summaryMarketValue summary)
    assertEqual
        "unknown figures"
        [Nothing, Nothing, Nothing, Nothing, Nothing]
        ( ($ summary)
            <$> [ summaryPurchaseCost
                , summaryGainLoss
                , summaryRealisedGain
                , summaryTotalProfit
                , summaryXirr
                ]
        )
    assertEqual "warnings" [MissingCost "XYZ"] ((.kind) <$> summaryWarnings summary)

unpricedForeignCash :: IO ()
unpricedForeignCash = do
    summary <-
        summaryOfLedger
            [ "2025-01-01"
            , "  assets:investments:cash   2000 EUR"
            , "  assets:cash:bank       -180000 INR"
            , "2025-01-02"
            , "  assets:investments:a        10 XYZ @ 100 EUR"
            , "  assets:investments:cash  -1000 EUR"
            , "P 2025-03-01 EUR 100 INR"
            , "P 2025-03-01 XYZ 120 EUR"
            ]
    assertEqual "market value" (Just 220000) (summaryMarketValue summary)
    assertEqual "total profit" (Just 40000) (summaryTotalProfit summary)

soldShort :: IO ()
soldShort = do
    let sale =
            [ "2025-01-01"
            , "  assets:investments:a    -5 XYZ @ 200 INR"
            , "  assets:cash:bank"
            , "P 2025-01-01 XYZ 200 INR"
            ]
        cover =
            [ "2025-02-01"
            , "  assets:investments:a     5 XYZ @ 150 INR"
            , "  assets:cash:bank"
            ]
    open <- summaryOfLedger sale
    assertEqual "open cost" Nothing (summaryPurchaseCost open)
    assertEqual "open gain" Nothing (summaryRealisedGain open)
    assertEqual "warnings" [SoldMoreThanHeld "XYZ"] ((.kind) <$> summaryWarnings open)
    covered <- summaryOfLedger (sale <> cover)
    assertEqual "covered cost" (Just 0) (summaryPurchaseCost covered)
    assertEqual "covered gain" (Just 250) (summaryRealisedGain covered)

boughtBeyondShort :: IO ()
boughtBeyondShort = do
    summary <-
        summaryOfLedger
            [ "2025-01-01"
            , "  assets:investments:a    -1 XYZ @ 100 INR"
            , "  assets:cash:bank"
            , "2025-01-02"
            , "  assets:investments:a    11 XYZ @ 100 INR"
            , "  assets:cash:bank"
            , "P 2025-01-02 XYZ 100 INR"
            ]
    assertEqual "cost" (Just 1000) (summaryPurchaseCost summary)
    assertEqual "realised gain" (Just 0) (summaryRealisedGain summary)
    assertEqual "warnings" [] (summaryWarnings summary)

recoveredOverdraft :: IO ()
recoveredOverdraft = do
    summary <-
        summaryOfLedger
            [ "P 2025-01-01 USD 80 INR"
            , "2025-01-01"
            , "  assets:investments:cash   -100 USD"
            , "  expenses:fees"
            , "2025-01-02"
            , "  assets:investments:cash   1000 USD @ 80 INR"
            , "  assets:cash:bank"
            , "2025-01-03"
            , "  assets:investments:cash   1000 USD @ 90 INR"
            , "  assets:cash:bank"
            ]
    assertEqual "cost" (Just 162000) (summaryPurchaseCost summary)

shortHasNoRate :: IO ()
shortHasNoRate = do
    summary <-
        summaryOfLedger
            [ "2025-01-01"
            , "  assets:investments:a    -5 XYZ @ 200 INR"
            , "  assets:cash:bank"
            , "2025-02-01"
            , "  assets:investments:a     5 XYZ @ 150 INR"
            , "  assets:cash:bank"
            ]
    assertEqual "profit" (Just 250) (summaryTotalProfit summary)
    assertEqual "rate" Nothing (summaryXirr summary)

undeclaredGain :: IO ()
undeclaredGain = do
    summary <-
        summaryOfLedger
            [ "2025-01-01"
            , "  assets:investments:b    10 AAPL @ 100 INR"
            , "  assets:cash:bank"
            , "2025-02-01"
            , "  assets:investments:b    -4 AAPL @ 100 INR"
            , "  assets:cash:bank       600 INR"
            , "  income:stcg           -200 INR"
            , "P 2025-02-01 AAPL 150 INR"
            ]
    assertEqual "realised gain" (Just 200) (summaryRealisedGain summary)
    assertEqual "net contribution" (Just 400) (summaryNetContribution summary)
    assertEqual "profit" (Just 500) (summaryTotalProfit summary)
    assertEqual
        "warnings"
        [UnmappedGainAccount "income:stcg"]
        ((.kind) <$> summaryWarnings summary)

saleBesideOtherIncome :: IO ()
saleBesideOtherIncome = do
    summary <- saleWithIncome "income:bonds"
    assertEqual "cost" (Just 600) (summaryPurchaseCost summary)
    assertEqual "realised gain" (Just 270) (summaryRealisedGain summary)
    assertEqual "unrealised gain" (Just 300) (summaryGainLoss summary)

-- | The account type says that a gain is booked, so the price in the sale is its cost.
declaredGain :: IO ()
declaredGain = do
    summary <- saleWithIncome "income:gains"
    assertEqual "cost" (Just 400) (summaryPurchaseCost summary)
    assertEqual "realised gain" (Just 70) (summaryRealisedGain summary)
    assertEqual "warnings" [] (summaryWarnings summary)

saleWithIncome :: Text.Text -> IO InvestmentSummary
saleWithIncome income =
    summaryOfLedger
        [ "2025-01-01"
        , "  assets:investments:b    10 AAPL @ 100 INR"
        , "  assets:cash:bank"
        , "2025-02-01"
        , "  assets:investments:b    -4 AAPL @ 150 INR"
        , "  assets:cash:bank       670 INR"
        , "  " <> income <> "    -70 INR"
        , "P 2025-02-01 AAPL 150 INR"
        ]

dividendBeforeOpening :: IO ()
dividendBeforeOpening = do
    context <-
        ledgerContext
            [ "2024-12-20"
            , "  assets:cash:bank          5 INR"
            , "  income:interest"
            , "2025-01-01"
            , "  assets:investments:b     10 AAPL @ 100 INR"
            , "  equity:opening"
            , "P 2025-12-01 AAPL 110 INR"
            ]
    let summary = summaryAtPrepared context Nothing (fromGregorian 2025 12 1)
    assertEqual "rate" (Just 0.1159) (roundTo 4 <$> summaryXirr summary)

brokeragePaidFromBroker :: IO ()
brokeragePaidFromBroker = do
    context <-
        ledgerContext
            [ "2025-01-01"
            , "  assets:investments:fd:cash    5000 INR"
            , "  assets:cash:bank"
            , "2025-02-01"
            , "  assets:investments:fd:stock     10 AAPL @ 100 INR"
            , "  expenses:tax                    50 INR"
            , "  assets:investments:fd:cash"
            ]
    let rows = summaryRowsAt context (Just "assets:investments:fd") ruleDay
    assertEqual
        "rows with their fees"
        [ (ChildAccount "assets:investments:fd:cash", Just 0)
        , (ChildAccount "assets:investments:fd:stock", Just 50)
        ]
        (fmap (fmap summaryFees) rows)

partlyCoveredShort :: IO ()
partlyCoveredShort = do
    summary <-
        summaryOfLedger
            [ "2025-01-01"
            , "  assets:investments:a   -10 XYZ @ 100 INR"
            , "  assets:cash:bank"
            , "2025-01-02"
            , "  assets:investments:a     4 XYZ @ 90 INR"
            , "  assets:cash:bank"
            , "P 2025-01-02 XYZ 90 INR"
            ]
    assertEqual "cost" Nothing (summaryPurchaseCost summary)
    assertEqual "warnings" [SoldMoreThanHeld "XYZ"] ((.kind) <$> summaryWarnings summary)

undeclaredExchangeGain :: IO ()
undeclaredExchangeGain = do
    summary <-
        summaryOfLedger
            [ "2025-01-01"
            , "  assets:investments:a    10 XYZ @ 100 INR"
            , "  assets:cash:bank"
            , "2025-02-01"
            , "  assets:investments:a   -10 XYZ @ 100 INR"
            , "  assets:investments:a     5 OTHER @ 240 INR"
            , "  income:stcg           -200 INR"
            , "P 2025-02-01 OTHER 240 INR"
            ]
    assertEqual
        "warnings"
        [UnmappedIncomeAccount "income:stcg"]
        ((.kind) <$> summaryWarnings summary)

unpricedPastPayment :: IO ()
unpricedPastPayment = do
    summary <-
        summaryOfLedger
            [ "2025-01-01"
            , "  assets:investments:a    10 MSFT @ 100 EUR"
            , "  assets:cash:bank     -1000 EUR"
            , "2025-02-01"
            , "  assets:investments:a   -10 MSFT @ 120 EUR"
            , "  assets:cash:bank      1200 EUR"
            , "P 2025-03-01 EUR 90 INR"
            ]
    assertEqual "profit" Nothing (summaryTotalProfit summary)
    assertEqual
        "warnings"
        [MissingPastPrice "INR" "EUR" (fromGregorian 2025 1 1)]
        ((.kind) <$> summaryWarnings summary)

purchaseFee :: IO ()
purchaseFee = do
    context <-
        ledgerContext
            [ "2025-01-01"
            , "  assets:investments:fd:one   1000 INR"
            , "  expenses:tax                  20 INR"
            , "  assets:cash:bank"
            , "2025-02-01"
            , "  assets:investments:fd:one     90 INR"
            , "  expenses:tax                  10 INR"
            , "  income:interest             -100 INR"
            ]
    let rows = summaryRowsAt context (Just "assets:investments:fd") ruleDay
    assertEqual
        "rows with their fees"
        [(ChildAccount "assets:investments:fd:one", Just 30)]
        (fmap (fmap summaryFees) rows)

moneyNamedFirst :: IO ()
moneyNamedFirst = do
    context <-
        ledgerContext
            [ "P 2025-01-01 USD 80 INR"
            , "P 2025-01-01 XYZ 60 USD"
            , "2025-01-01"
            , "  assets:investments:cash   1000 USD"
            , "  equity:opening"
            , "2025-01-02"
            , "  assets:investments:cash   -500 USD"
            , "  assets:investments:a        10 XYZ"
            ]
    let figure read' account = read' (summaryAtPrepared context (Just account) ruleDay)
    assertEqual
        "the shares cost what was paid"
        (Just 40000)
        (figure summaryPurchaseCost "assets:investments:a")
    assertEqual
        "the money has no gain"
        (Just 0)
        (figure summaryRealisedGain "assets:investments:cash")

writtenOff :: IO ()
writtenOff = do
    summary <-
        summaryOfLedger
            [ "2025-01-01"
            , "  assets:investments:a    10 XYZ @ 100 INR"
            , "  assets:cash:bank"
            , "P 2025-01-20 XYZ 20 INR"
            , "2025-02-01"
            , "  assets:investments:a   -10 XYZ"
            , "  expenses:written-off    10 XYZ"
            ]
    assertEqual "profit" (Just (-1000)) (summaryTotalProfit summary)
    assertEqual "net contribution" (Just 1000) (summaryNetContribution summary)
    assertEqual "fees" (Just 200) (summaryFees summary)

unmappedIncome :: IO ()
unmappedIncome = do
    summary <-
        summaryOfLedger
            [ "2025-01-01"
            , "  assets:investments:b    1000 INR"
            , "  income:bonus"
            ]
    assertEqual "income" (Just 0) (summaryAttributedIncome summary)
    assertEqual
        "warnings"
        [UnmappedIncomeAccount "income:bonus"]
        ((.kind) <$> summaryWarnings summary)

datedByItsPosting :: IO ()
datedByItsPosting = do
    context <-
        ledgerContext
            [ "2027-01-02"
            , "  assets:investments:a    10 XYZ @ 100 INR  ; date:2025-03-02"
            , "  assets:cash:bank     -1000 INR            ; date:2025-03-05"
            ]
    assertEqual
        "first day"
        (Just (fromGregorian 2025 3 2))
        (firstInvestmentDay context Nothing)
    assertEqual
        "cost"
        (Just 1000)
        (summaryPurchaseCost (summaryAtPrepared context Nothing (fromGregorian 2025 3 2)))

summaryOfLedger :: [Text.Text] -> IO InvestmentSummary
summaryOfLedger entries = do
    context <- ledgerContext entries
    pure (summaryAtPrepared context Nothing ruleDay)

ruleDay :: Day
ruleDay = fromGregorian 2025 12 31

ledgerContext :: [Text.Text] -> IO InvestmentPerformanceContext
ledgerContext entries =
    withTemporaryDirectory "investment-rules" $ \directory -> do
        let path = directory <> "/main.journal"
        Text.writeFile path (Text.unlines (declarations <> entries))
        loaded <- loadSnapshot (Text.pack path)
        case loaded of
            Left problem -> assertFailure (show problem)
            Right snapshot ->
                pure $
                    prepareInvestmentPerformance
                        snapshot
                        ruleDay
                        testAssetClasses
                        ruleMappings
                        "INR"
  where
    declarations = ["account income:gains  ; type: G", ""]

ruleMappings :: InvestmentMappings
ruleMappings =
    mappingsOrEmpty
        [ InvestmentMapping
            { assetAccount = assetAccount "assets:investments:a"
            , performanceAccounts =
                [ performanceAccount "income:gains:a" RealisedGain
                , performanceAccount "expenses:written-off" Fee
                ]
            }
        , InvestmentMapping
            { assetAccount = assetAccount "assets:investments:fd"
            , performanceAccounts =
                [ performanceAccount "income:interest" Interest
                , performanceAccount "expenses:tax" Fee
                ]
            }
        ]

retainedFdInterest :: IO ()
retainedFdInterest = do
    snapshotResult <- loadSnapshot "test/fixtures/investments.journal"
    mappings <-
        case mkInvestmentMappings [fdMapping] of
            Left message -> assertFailure (show message) >> fail "invalid mapping"
            Right value -> pure value
    case snapshotResult of
        Left loadError -> assertFailure (show loadError)
        Right snapshot -> do
            let summary =
                    summaryOf
                        snapshot
                        testAssetClasses
                        mappings
                        "INR"
                        (Just "assets:investments:fd:hdfc")
                        (fromGregorian 2026 3 31)
            assertEqual "market value" (Just 107000) (summaryMarketValue summary)
            assertEqual "interest income" (Just 7000) (summaryAttributedIncome summary)
            assertEqual "principal cost" (Just 100000) (summaryPurchaseCost summary)
            assertEqual "unrealised gain" (Just 0) (summaryGainLoss summary)
            assertEqual "total profit" (Just 7000) (summaryTotalProfit summary)
            assertAnnualRate "XIRR" (summaryXirr summary) 0.07 0.071
            assertEqual "completeness" Complete (summaryCompleteness summary)

fdMapping :: InvestmentMapping
fdMapping =
    InvestmentMapping
        { assetAccount = assetAccount "assets:investments:fd:hdfc"
        , performanceAccounts =
            [performanceAccount "income:investments:fd:interest" Interest]
        }

assetAccount :: Text.Text -> AssetAccount
assetAccount = either (error . Text.unpack) id . mkAssetAccount

performanceAccount :: Text.Text -> PerformanceRole -> PerformanceAccount
performanceAccount name role =
    PerformanceAccount{account = either (error . Text.unpack) id (mkAccountName name), role}

mappingWithoutPerformance :: Text.Text -> InvestmentMapping
mappingWithoutPerformance asset =
    InvestmentMapping{assetAccount = assetAccount asset, performanceAccounts = []}

descendantFdInterest :: IO ()
descendantFdInterest = do
    snapshotResult <- loadSnapshot "test/fixtures/investment-descendant.journal"
    mappings <-
        case mkInvestmentMappings [parentFdMapping] of
            Left message -> assertFailure (show message) >> fail "invalid mapping"
            Right value -> pure value
    case snapshotResult of
        Left loadError -> assertFailure (show loadError)
        Right snapshot -> do
            let summary =
                    summaryOf
                        snapshot
                        testAssetClasses
                        mappings
                        "INR"
                        (Just "assets:investments:fd:hdfc")
                        (fromGregorian 2026 3 31)
            assertEqual "market value" (Just 107000) (summaryMarketValue summary)
            assertEqual "selected interest income" (Just 7000) (summaryAttributedIncome summary)
            assertEqual "principal cost" (Just 100000) (summaryPurchaseCost summary)
            assertEqual "total profit" (Just 7000) (summaryTotalProfit summary)
            assertAnnualRate "XIRR" (summaryXirr summary) 0.07 0.071
            assertEqual "completeness" Complete (summaryCompleteness summary)

parentFdMapping :: InvestmentMapping
parentFdMapping =
    InvestmentMapping
        { assetAccount = assetAccount "assets:investments:fd"
        , performanceAccounts =
            [performanceAccount "income:investments:fd:interest" Interest]
        }

partialDisposal :: IO ()
partialDisposal = do
    snapshotResult <- loadSnapshot "test/fixtures/investments.journal"
    mappings <-
        case mkInvestmentMappings [equityMapping] of
            Left message -> assertFailure (show message) >> fail "invalid mapping"
            Right value -> pure value
    case snapshotResult of
        Left loadError -> assertFailure (show loadError)
        Right snapshot -> do
            let summary =
                    summaryOf
                        snapshot
                        testAssetClasses
                        mappings
                        "INR"
                        (Just "assets:investments:equity:xyz")
                        (fromGregorian 2026 3 31)
                flows =
                    flowsIn
                        snapshot
                        mappings
                        (Just "assets:investments:equity:xyz")
                        (fromGregorian 2026 3 31)
            assertEqual "remaining market value" (Just 900) (summaryMarketValue summary)
            assertEqual "remaining cost" (Just 600) (summaryPurchaseCost summary)
            assertEqual "unrealised gain" (Just 300) (summaryGainLoss summary)
            assertEqual "realised gain" (Just 200) (summaryRealisedGain summary)
            assertEqual "total profit" (Just 500) (summaryTotalProfit summary)
            assertEqual
                "XIRR uses actual purchase and sale cash"
                (Just [-1000, 600])
                (fmap (fmap cashFlowAmount) flows)

foreignAcquisitionCost :: IO ()
foreignAcquisitionCost = do
    snapshotResult <- loadSnapshot "test/fixtures/investments.journal"
    mappings <-
        case mkInvestmentMappings [mappingWithoutPerformance "assets:investments:equity"] of
            Left message -> assertFailure (show message) >> fail "invalid mapping"
            Right value -> pure value
    case snapshotResult of
        Left loadError -> assertFailure (show loadError)
        Right snapshot -> do
            let summary =
                    summaryOf
                        snapshot
                        testAssetClasses
                        mappings
                        "INR"
                        (Just "assets:investments:equity:foreign")
                        (fromGregorian 2026 3 31)
            assertEqual "market value" (Just 12750) (summaryMarketValue summary)
            assertEqual "historical INR cost" (Just 8000) (summaryPurchaseCost summary)
            assertEqual "unrealised gain" (Just 4750) (summaryGainLoss summary)
            assertEqual "total profit" (Just 4750) (summaryTotalProfit summary)
            assertEqual "completeness inherited from parent" Complete (summaryCompleteness summary)

foreignCashHistoricalCost :: IO ()
foreignCashHistoricalCost = do
    snapshotResult <- loadSnapshot "test/fixtures/investment-foreign-cash.journal"
    mappings <-
        case mkInvestmentMappings [mappingWithoutPerformance "assets:cash:brokerage"] of
            Left message -> assertFailure (show message) >> fail "invalid mapping"
            Right value -> pure value
    case snapshotResult of
        Left loadError -> assertFailure (show loadError)
        Right snapshot -> do
            let summary =
                    summaryOf
                        snapshot
                        testAssetClasses
                        mappings
                        "INR"
                        (Just "assets:cash:brokerage")
                        (fromGregorian 2025 2 28)
            assertEqual
                "market value uses the latest monthly FX price"
                (Just 8200)
                (summaryMarketValue summary)
            assertEqual
                "historical cost uses acquisition-date FX"
                (Just 8000)
                (summaryPurchaseCost summary)
            assertEqual "foreign cash gain" (Just 200) (summaryGainLoss summary)
            assertEqual "completeness" Complete (summaryCompleteness summary)

externalCashFlows :: IO ()
externalCashFlows = do
    snapshotResult <- loadSnapshot "test/fixtures/investment-xirr.journal"
    mappings <-
        case mkInvestmentMappings [xirrMapping] of
            Left message -> assertFailure (show message) >> fail "invalid mapping"
            Right value -> pure value
    case snapshotResult of
        Left loadError -> assertFailure (show loadError)
        Right snapshot -> do
            let flows =
                    flowsIn
                        snapshot
                        mappings
                        (Just "assets:investments:fund")
                        (fromGregorian 2025 6 1)
            assertEqual
                "only investor cash movements remain"
                (Just [-100, 0, 0, 5, 0, -3])
                (fmap (fmap cashFlowAmount) flows)
            assertEqual
                "cash flows retain their transaction dates"
                (Just (fromGregorian 2025 1 1))
                (fmap (fmap cashFlowDate) flows >>= safeHead)

summaryXirrAnnualised :: IO ()
summaryXirrAnnualised = do
    snapshotResult <- loadSnapshot "test/fixtures/investment-xirr.journal"
    mappings <-
        case mkInvestmentMappings [xirrMapping] of
            Left message -> assertFailure (show message) >> fail "invalid mapping"
            Right value -> pure value
    case snapshotResult of
        Left loadError -> assertFailure (show loadError)
        Right snapshot -> do
            let summary =
                    summaryOf
                        snapshot
                        testAssetClasses
                        mappings
                        "INR"
                        (Just "assets:investments:fund")
                        (fromGregorian 2025 6 1)
            assertAnnualRate "summary XIRR" (summaryXirr summary) 0.2 0.3

ambiguousXirr :: IO ()
ambiguousXirr = do
    snapshotResult <- loadSnapshot "test/fixtures/investment-ambiguous-xirr.journal"
    mappings <-
        case mkInvestmentMappings [ambiguousMapping] of
            Left message -> assertFailure (show message) >> fail "invalid mapping"
            Right value -> pure value
    case snapshotResult of
        Left loadError -> assertFailure (show loadError)
        Right snapshot -> do
            let result =
                    summaryOf
                        snapshot
                        testAssetClasses
                        mappings
                        "INR"
                        (Just "assets:investments:ambiguous")
                        (fromGregorian 2026 1 1)
            assertEqual "ambiguous XIRR yields no rate" Nothing (summaryXirr result)
            assertBool
                "an ambiguous XIRR must surface a warning or leave the summary incomplete"
                (not (null (summaryWarnings result)) || summaryCompleteness result /= Complete)

ambiguousMapping :: InvestmentMapping
ambiguousMapping =
    mappingWithoutPerformance "assets:investments:ambiguous"

assetClassAllowlist :: IO ()
assetClassAllowlist = do
    snapshotResult <- loadSnapshot "test/fixtures/investments.journal"
    assetClasses <-
        case mkAssetClassMappings
            [ AssetClassMapping
                Equity
                (assetAccount "assets:investments:equity:xyz" :| [])
                Nothing
            ] of
            Left message -> assertFailure (show message) >> pure emptyAssetClassMappings
            Right value -> pure value
    mappings <-
        case mkInvestmentMappings [equityMapping] of
            Left message -> assertFailure (show message) >> pure emptyInvestmentMappings
            Right value -> pure value
    case snapshotResult of
        Left loadError -> assertFailure (show loadError)
        Right snapshot -> do
            let summary =
                    summaryOf
                        snapshot
                        assetClasses
                        mappings
                        "INR"
                        Nothing
                        (fromGregorian 2026 3 31)
            assertEqual
                "only the configured account contributes market value"
                (Just 900)
                (summaryMarketValue summary)
            assertEqual
                "only the configured account contributes purchase cost"
                (Just 600)
                (summaryPurchaseCost summary)

settledAccount :: IO ()
settledAccount = do
    snapshotResult <- loadSnapshot "test/fixtures/investments.journal"
    case snapshotResult of
        Left loadError -> assertFailure (show loadError)
        Right snapshot ->
            assertEqual
                "settled account completeness"
                Complete
                ( summaryCompleteness
                    ( summaryOf
                        snapshot
                        testAssetClasses
                        emptyInvestmentMappings
                        "INR"
                        (Just "assets:investments:equity:xyz")
                        (fromGregorian 2026 4 1)
                    )
                )

xirrMapping :: InvestmentMapping
xirrMapping =
    InvestmentMapping
        { assetAccount = assetAccount "assets:investments:fund"
        , performanceAccounts =
            [ performanceAccount "income:investments:fund:dividend" Interest
            , performanceAccount "expenses:investments:fund:fee" Fee
            ]
        }

assertAnnualRate :: String -> Maybe Decimal -> Decimal -> Decimal -> IO ()
assertAnnualRate label actual lower upper =
    case actual of
        Nothing -> assertFailure (label <> " was unavailable")
        Just value -> assertBool label (value > lower && value < upper)

summaryOf ::
    Snapshot ->
    AssetClassMappings ->
    InvestmentMappings ->
    Text.Text ->
    Maybe Text.Text ->
    Day ->
    InvestmentSummary
summaryOf snapshot assetClasses mappings commodity scope day =
    summaryAtPrepared
        (prepareInvestmentPerformance snapshot day assetClasses mappings commodity)
        scope
        day

flowsIn :: Snapshot -> InvestmentMappings -> Maybe Text.Text -> Day -> Maybe [CashFlow]
flowsIn snapshot mappings scope day =
    moneyFlowsAt
        (prepareInvestmentPerformance snapshot day testAssetClasses mappings "INR")
        scope
        day

safeHead :: [value] -> Maybe value
safeHead [] = Nothing
safeHead (value : _) = Just value

contiguousMonthlyPeriods :: IO ()
contiguousMonthlyPeriods =
    assertEqual
        "every month from the first transaction through the latest date"
        ["2025-01", "2025-02", "2025-03", "2025-04"]
        ( (\(key, _, _) -> key)
            <$> reportPeriods EveryMonth (fromGregorian 2025 1 15) (fromGregorian 2025 4 20)
        )

equityMapping :: InvestmentMapping
equityMapping =
    InvestmentMapping
        { assetAccount = assetAccount "assets:investments:equity:xyz"
        , performanceAccounts =
            [performanceAccount "income:investments:xyz:gains" RealisedGain]
        }

testAssetClasses :: AssetClassMappings
testAssetClasses =
    case mkAssetClassMappings
        [ AssetClassMapping Equity (assetAccount "assets:investments" :| []) Nothing
        , AssetClassMapping Cash (assetAccount "assets:cash:brokerage" :| []) Nothing
        ] of
        Left _ -> emptyAssetClassMappings
        Right value -> value

-- | Wide enough to cover every account touched by the edge-case journals.
edgeCaseAssetClasses :: AssetClassMappings
edgeCaseAssetClasses =
    case mkAssetClassMappings
        [ AssetClassMapping Equity (assetAccount "assets:investments" :| []) Nothing
        , AssetClassMapping Cash (assetAccount "assets:cash" :| []) Nothing
        ] of
        Left _ -> emptyAssetClassMappings
        Right value -> value

{- | (label, journal path, asset classes, investment mappings, scopes to check):
every fixture is checked at scope = Nothing plus at least one narrower scope.
Sampled by the investment summary invariants property.
-}
scopeScanFixtures ::
    [(String, Text.Text, AssetClassMappings, InvestmentMappings, [Maybe Text.Text])]
scopeScanFixtures =
    [
        ( "investments.journal"
        , "test/fixtures/investments.journal"
        , testAssetClasses
        , investmentsJournalMappings
        , [Nothing, Just "assets:investments:equity:xyz"]
        )
    ,
        ( "investment-descendant.journal"
        , "test/fixtures/investment-descendant.journal"
        , testAssetClasses
        , parentFdMappings
        , [Nothing, Just "assets:investments:fd:hdfc"]
        )
    ,
        ( "investment-foreign-cash.journal"
        , "test/fixtures/investment-foreign-cash.journal"
        , testAssetClasses
        , foreignCashMappings
        , [Nothing, Just "assets:cash:brokerage"]
        )
    ,
        ( "investment-xirr.journal"
        , "test/fixtures/investment-xirr.journal"
        , testAssetClasses
        , xirrJournalMappings
        , [Nothing, Just "assets:investments:fund:b"]
        )
    ,
        ( "investment-ambiguous-xirr.journal"
        , "test/fixtures/investment-ambiguous-xirr.journal"
        , testAssetClasses
        , ambiguousJournalMappings
        , [Nothing]
        )
    ,
        ( "investment-gapped-price.journal"
        , "test/fixtures/investment-gapped-price.journal"
        , edgeCaseAssetClasses
        , emptyInvestmentMappings
        , [Nothing]
        )
    ,
        ( "investment-never-priced.journal"
        , "test/fixtures/investment-never-priced.journal"
        , edgeCaseAssetClasses
        , emptyInvestmentMappings
        , [Nothing]
        )
    ,
        ( "investment-gain-fee-roles.journal"
        , "test/fixtures/investment-gain-fee-roles.journal"
        , edgeCaseAssetClasses
        , bug6Mappings
        , [Nothing, Just "assets:investments:equity"]
        )
    ,
        ( "investment-dust-commodity.journal"
        , "test/fixtures/investment-dust-commodity.journal"
        , edgeCaseAssetClasses
        , emptyInvestmentMappings
        , [Nothing]
        )
    ,
        ( "investment-nested-mapping.journal"
        , "test/fixtures/investment-nested-mapping.journal"
        , edgeCaseAssetClasses
        , nestedMappings
        , [Nothing, Just "assets:investments", Just "assets:investments:equity:xyz"]
        )
    ]

investmentsJournalMappings :: InvestmentMappings
investmentsJournalMappings = mappingsOrEmpty [fdMapping, equityMapping]

parentFdMappings :: InvestmentMappings
parentFdMappings = mappingsOrEmpty [parentFdMapping]

foreignCashMappings :: InvestmentMappings
foreignCashMappings = mappingsOrEmpty [InvestmentMapping (assetAccount "assets:cash:brokerage") []]

xirrJournalMappings :: InvestmentMappings
xirrJournalMappings = mappingsOrEmpty [xirrMapping]

ambiguousJournalMappings :: InvestmentMappings
ambiguousJournalMappings = mappingsOrEmpty [ambiguousMapping]

bug6Mappings :: InvestmentMappings
bug6Mappings =
    mappingsOrEmpty
        [ InvestmentMapping
            { assetAccount = assetAccount "assets:investments:equity"
            , performanceAccounts =
                [ performanceAccount "income:investments:xyz:gains" RealisedGain
                , performanceAccount "expenses:investments:fee" Fee
                ]
            }
        ]

{- | Parent and child both map to the same asset class, so a scope nested inside
either exercises 'mappedAssetScope' and 'transactionMatchesScope' together.
-}
nestedMappings :: InvestmentMappings
nestedMappings =
    mappingsOrEmpty
        [ InvestmentMapping
            { assetAccount = assetAccount "assets:investments"
            , performanceAccounts =
                [performanceAccount "income:investments:dividend" Interest]
            }
        ]

mappingsOrEmpty :: [InvestmentMapping] -> InvestmentMappings
mappingsOrEmpty mappings =
    case mkInvestmentMappings mappings of
        Left _ -> emptyInvestmentMappings
        Right value -> value

-- | Compares a per-day reference list with the bulk timeline, day by day.
assertDaySummariesMatch :: [Day] -> [InvestmentSummary] -> [InvestmentSummary] -> IO ()
assertDaySummariesMatch days expected actual = do
    assertEqual "same number of results" (length expected) (length actual)
    sequence_
        [ assertSummaryWithWarningsEqual ("day " <> show day) perDay bulk
        | (day, perDay, bulk) <- zip3 days expected actual
        ]

assertSummaryWithWarningsEqual :: String -> InvestmentSummary -> InvestmentSummary -> IO ()
assertSummaryWithWarningsEqual label expected actual = do
    assertSummaryEqual label expected actual
    assertEqual (label <> " warnings") (summaryWarnings expected) (summaryWarnings actual)

assertSummaryEqual :: String -> InvestmentSummary -> InvestmentSummary -> IO ()
assertSummaryEqual label expected actual = do
    assertEqual
        (label <> " marketValue")
        (summaryMarketValue expected)
        (summaryMarketValue actual)
    assertEqual
        (label <> " purchaseCost")
        (summaryPurchaseCost expected)
        (summaryPurchaseCost actual)
    assertEqual
        (label <> " gainLoss")
        (summaryGainLoss expected)
        (summaryGainLoss actual)
    assertEqual
        (label <> " xirr")
        (summaryXirr expected)
        (summaryXirr actual)
    assertEqual
        (label <> " attributedIncome")
        (summaryAttributedIncome expected)
        (summaryAttributedIncome actual)
    assertEqual
        (label <> " realisedGain")
        (summaryRealisedGain expected)
        (summaryRealisedGain actual)
    assertEqual
        (label <> " totalProfit")
        (summaryTotalProfit expected)
        (summaryTotalProfit actual)
    assertEqual
        (label <> " completeness")
        (summaryCompleteness expected)
        (summaryCompleteness actual)

{- | A scenario pairs one fixture and its configured asset classes and investment
mappings with one of that fixture's configured scopes. The fixture-matrix label
is display-only and unused here.
-}
genSummaryScenario :: Gen (Text.Text, AssetClassMappings, InvestmentMappings, Maybe Text.Text)
genSummaryScenario = do
    (_, path, assetClasses, mappings, scopes) <- Gen.element scopeScanFixtures
    scope <- Gen.element scopes
    pure (path, assetClasses, mappings, scope)

{- | The summary's own decomposition, sampled over the existing fixture matrix
rather than a hand-picked case list.
-}
investmentSummaryInvariantsTests :: TestTree
investmentSummaryInvariantsTests =
    testGroup
        "investment summary invariants"
        [ testProperty
            "the parts of value and of profit add up"
            investmentSummaryDecomposition
        , testProperty
            "asset-class labels do not affect attribution"
            assetClassLabelsDoNotAffectSummary
        ]

investmentSummaryDecomposition :: Property
investmentSummaryDecomposition =
    property $ do
        (path, assetClasses, mappings, scope) <- forAll genSummaryScenario
        snapshot <- loadScenarioSnapshot path
        let day = lastEntryDay snapshot
            context = prepareInvestmentPerformance snapshot day assetClasses mappings "INR"
            result = summaryAtPrepared context scope day
            sumOf = fmap sum . traverse ($ result)
        footnote ("fixture " <> Text.unpack path <> " scope " <> show scope)
        for_ (sumOf [summaryPurchaseCost, summaryRetainedIncome, summaryGainLoss]) $ \parts ->
            summaryMarketValue result === Just parts
        for_
            (sumOf [summaryGainLoss, summaryAttributedIncome, summaryRealisedGain, paidFees])
            $ \parts -> summaryTotalProfit result === Just parts
  where
    paidFees = fmap negate . summaryFees

{- | Reclassifying an account from Equity to Debt (or Cash to Other) keeps the
same account prefixes, so attribution and valuation must not change. Only the
configured prefixes drive the summary; the asset-class label does not.
-}
assetClassLabelsDoNotAffectSummary :: Property
assetClassLabelsDoNotAffectSummary =
    property $ do
        snapshot <- forAll genInvestmentSnapshot
        scope <- forAll (Gen.element [Nothing, Just "assets:investments", Just "assets:property"])
        let day = lastEntryDay snapshot
            labelled =
                prepareInvestmentPerformance
                    snapshot
                    (lastEntryDay snapshot)
                    generatedAssetClasses
                    generatedMappings
                    displayCommodity
            relabelled =
                prepareInvestmentPerformance
                    snapshot
                    (lastEntryDay snapshot)
                    generatedAssetClassesRelabelled
                    generatedMappings
                    displayCommodity
        footnote ("scope " <> show scope <> ", latest " <> show day)
        liftIO $
            assertSummaryWithWarningsEqual
                "same prefixes, different asset-class label"
                (summaryAtPrepared labelled scope day)
                (summaryAtPrepared relabelled scope day)

loadScenarioSnapshot :: Text.Text -> PropertyT IO Snapshot
loadScenarioSnapshot path = do
    loaded <- liftIO (loadSnapshot path)
    case loaded of
        Left loadError -> do
            footnote (show loadError)
            failure
        Right snapshot -> pure snapshot

{- | Asset classes for generated ledgers. 'genSnapshot' builds single-commodity
transactions against @assets:cash@, @assets:investments@, and @assets:property@,
so this matrix needs a Cash prefix that covers the generated cash accounts.
-}
generatedAssetClasses :: AssetClassMappings
generatedAssetClasses =
    either (error . Text.unpack) id $
        mkAssetClassMappings
            [ AssetClassMapping Equity (assetAccount "assets:investments" :| []) Nothing
            , AssetClassMapping Cash (assetAccount "assets:cash" :| []) Nothing
            , AssetClassMapping Property (assetAccount "assets:property" :| []) Nothing
            ]

{- | The same account prefixes as 'generatedAssetClasses' with different
asset-class labels. The label is an allowlist and presentation concern, so the
computed summary must be identical.
-}
generatedAssetClassesRelabelled :: AssetClassMappings
generatedAssetClassesRelabelled =
    either (error . Text.unpack) id $
        mkAssetClassMappings
            [ AssetClassMapping Debt (assetAccount "assets:investments" :| []) Nothing
            , AssetClassMapping Other (assetAccount "assets:cash" :| []) Nothing
            , AssetClassMapping Hybrid (assetAccount "assets:property" :| []) Nothing
            ]

{- | Investment mappings covering the generated performance accounts. The
property mapping deliberately has no performance accounts, matching the
generator's no-income property postings.
-}
generatedMappings :: InvestmentMappings
generatedMappings =
    either (error . Text.unpack) id $
        mkInvestmentMappings
            [ InvestmentMapping
                { assetAccount = assetAccount "assets:investments"
                , performanceAccounts =
                    [ performanceAccount "income:capital:gains" RealisedGain
                    , performanceAccount "income:salary" Interest
                    ]
                }
            , InvestmentMapping
                { assetAccount = assetAccount "assets:property"
                , performanceAccounts = []
                }
            ]

{- | Nonempty generated ledgers only: the bulk-equals-singular properties are
vacuous without at least one transaction the configured asset classes recognise.
-}
genInvestmentSnapshot :: Gen Snapshot
genInvestmentSnapshot = Gen.filter hasInvestments genSnapshot
  where
    hasInvestments snapshot =
        isJust (firstInvestmentDay (generatedContext snapshot) Nothing)

{- | The generated counterpart of the fixture matrices: over random valid
single-commodity ledgers, every bulk entry point must equal the singular per-day
or per-scope functions it replaces.
-}
generatedBulkEquivalenceTests :: TestTree
generatedBulkEquivalenceTests =
    testGroup
        "generated bulk equivalence"
        [ testProperty
            "summary timeline equals per-day summaries"
            generatedSummariesMatch
        ]

generatedSummariesMatch :: Property
generatedSummariesMatch =
    property $ do
        snapshot <- forAll genInvestmentSnapshot
        cadence <- forAll genCadence
        scope <- forAll (Gen.element [Nothing, Just "assets:investments"])
        let days = generatedDays snapshot scope cadence
            context = generatedContext snapshot
            bulk = summariesAtPrepared context scope days
            perDay = fmap (summaryAtPrepared context scope) days
        footnoteGeneratedScenario snapshot scope cadence days
        liftIO (assertDaySummariesMatch days perDay bulk)

generatedContext :: Snapshot -> InvestmentPerformanceContext
generatedContext snapshot =
    prepareInvestmentPerformance
        snapshot
        (lastEntryDay snapshot)
        generatedAssetClasses
        generatedMappings
        displayCommodity

generatedDays :: Snapshot -> Maybe Text.Text -> Cadence -> [Day]
generatedDays snapshot scope cadence =
    [ end
    | firstDay <- maybeToList (firstInvestmentDay (generatedContext snapshot) scope)
    , (_, _, end) <- reportPeriods cadence firstDay (lastEntryDay snapshot)
    ]

footnoteGeneratedScenario ::
    Snapshot -> Maybe Text.Text -> Cadence -> [Day] -> PropertyT IO ()
footnoteGeneratedScenario snapshot scope cadence days =
    footnote
        ( "generated ledger with "
            <> show (length snapshot.transactions)
            <> " transactions, latest "
            <> show (lastEntryDay snapshot)
            <> ", scope "
            <> show scope
            <> ", "
            <> show cadence
            <> ", "
            <> show (length days)
            <> " days"
        )
