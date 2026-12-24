module Hedger.Domain.CashflowSpec (
    cashflowSpec,
) where

import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (addGregorianMonthsClip, fromGregorian, toGregorian)
import Hedgehog (Property, cover, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, testCase)
import Test.Tasty.Hedgehog (testProperty)

import Hledger.Data.Amount (mixed, num)
import Hledger.Data.Journal (nulljournal)
import Hledger.Data.Posting (nullposting)
import Hledger.Data.Transaction (nulltransaction)
import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.Account (DisplayDepth (..))
import Hedger.Domain.Cashflow (
    BreakdownItem (..),
    CashflowFigures (..),
    TimelinePoint (..),
    computeCashflow,
 )
import Hedger.Domain.Period (Cadence (..), monthKey, monthOfYearValue)
import Hedger.Domain.Snapshot (Snapshot (..), mkSnapshot)
import Hedger.Generators (
    LedgerEntry (..),
    accountTypeOf,
    accountsOfTypes,
    displayCommodity,
    genCadence,
    genFiscalStart,
    genLedgerEntries,
    genPricedLedger,
    genSnapshot,
    pricedSnapshot,
    typedSnapshot,
 )
import Hedger.TestHelpers (lastEntryDay, sumQuantities)

cashflowSpec :: TestTree
cashflowSpec =
    testGroup
        "cashflow"
        [ testCase "refunds reduce the depth-collapsed expense balance" refundGrouping
        , testCase "refund-only categories retain negative balances" refundSign
        , testCase "income uses credit-normal signs, including reversals" incomeSigns
        , testCase "fully reimbursed categories disappear after grouping" fullyReimbursed
        , testGroup
            "cashflow conservation"
            [ testProperty
                "income breakdown magnitude is invariant under display depth"
                incomeDepthInvariance
            , testProperty
                "expense breakdown magnitude is invariant under display depth"
                expenseDepthInvariance
            , testProperty
                "income less expenses is net in every period"
                netIsIncomeLessExpenses
            , testProperty
                "each breakdown sums to its side of the timeline"
                breakdownsMatchTimeline
            , testProperty
                "an income or expense posting changes only its own side of its posting month"
                flowChangesOnlyItsMonth
            , testProperty
                "a fiscal year is the sum of its months"
                yearIsTheSumOfItsMonths
            , testProperty
                "an unpriced posting changes no amount and marks only its own period"
                unpricedPostingIsLocal
            ]
        ]

yearIsTheSumOfItsMonths :: Property
yearIsTheSumOfItsMonths =
    property $ do
        snapshot <- uncurry pricedSnapshot <$> forAll genPricedLedger
        fiscalStart <- forAll genFiscalStart
        let months = (flowsBy EveryMonth snapshot).timeline
            years = (flowsBy (EveryFiscalYear fiscalStart) snapshot).timeline
            monthsOf year =
                filter (within year.startDate . (.startDate)) months
        cover 10 "several years" (length years > 1)
        for_ years $ \year -> do
            startMonth year.startDate === monthOfYearValue fiscalStart
            (year.positive, year.negative)
                === (sum ((.positive) <$> monthsOf year), sum ((.negative) <$> monthsOf year))
        sum ((.net) <$> years) === sum ((.net) <$> months)
  where
    startMonth day = let (_, month, _) = toGregorian day in month
    within start day = day >= start && day < addGregorianMonthsClip 12 start
    flowsBy cadence snapshot =
        computeCashflow
            snapshot
            snapshot.transactions
            (lastEntryDay snapshot)
            cadence
            displayCommodity
            Nothing
            Nothing
            Depth1
            Depth1

refundGrouping :: Assertion
refundGrouping =
    assertEqual "net expenses, not gross magnitudes" [("expenses:travel", 70)] $
        fmap
            (\item -> (item.account, item.quantity))
            (cashflowFigures reimbursementSnapshot EveryMonth Depth2).expenseBreakdownItems

refundSign :: Assertion
refundSign =
    assertEqual "refund remains negative" [("expenses:travel:refund", -30)] $
        fmap (\item -> (item.account, item.quantity)) $
            filter
                ((< 0) . (.quantity))
                (cashflowFigures reimbursementSnapshot EveryMonth Depth3).expenseBreakdownItems

incomeSigns :: Assertion
incomeSigns =
    assertEqual "income and reversal signs" [("income:reversal", -20), ("income:salary", 200)] $
        fmap
            (\item -> (item.account, item.quantity))
            (cashflowFigures reimbursementSnapshot EveryMonth Depth2).incomeBreakdownItems

fullyReimbursed :: Assertion
fullyReimbursed =
    assertEqual "zero net category omitted" 0 $
        length $
            ( cashflowFigures
                (snapshotWith [("expenses:travel:cost", 30), ("expenses:travel:refund", -30)])
                EveryMonth
                Depth2
            ).expenseBreakdownItems

reimbursementSnapshot :: Snapshot
reimbursementSnapshot =
    snapshotWith
        [ ("expenses:travel:cost", 100)
        , ("expenses:travel:refund", -30)
        , ("income:salary", -200)
        , ("income:reversal", 20)
        ]

snapshotWith :: [(Text, Integer)] -> Snapshot
snapshotWith entries =
    mkSnapshot
        nulljournal
            { Hledger.jaccounttypes =
                Map.fromList
                    [ ("expenses:travel:cost", Hledger.Expense)
                    , ("expenses:travel:refund", Hledger.Expense)
                    , ("income:salary", Hledger.Revenue)
                    , ("income:reversal", Hledger.Revenue)
                    , ("assets:bank", Hledger.Asset)
                    ]
            , Hledger.jtxns = [transaction]
            }
        "md5:reimbursement"
  where
    transaction =
        nulltransaction
            { Hledger.tdate = fromGregorian 2024 5 24
            , Hledger.tpostings =
                fmap (uncurry posting) (entries <> [("assets:bank", balancingQuantity)])
            }
    balancingQuantity = negate (sum (fmap snd entries))
    posting account quantity =
        nullposting
            { Hledger.paccount = account
            , Hledger.pdate = Just (fromGregorian 2024 5 24)
            , Hledger.pamount = mixed [amount quantity]
            }
    amount quantity = (num (fromInteger quantity)){Hledger.acommodity = displayCommodity}

netIsIncomeLessExpenses :: Property
netIsIncomeLessExpenses =
    property $ do
        entries <- forAll genLedgerEntries
        cadence <- forAll genCadence
        let figures = cashflowFigures (typedSnapshot entries) cadence Depth1
        cover 10 "a month whose refunds exceed its expenses" $
            any (< 0) (Map.fromListWith (+) (concatMap monthlyExpense entries))
        for_ figures.timeline $ \point ->
            point.positive - point.negative === point.net
  where
    monthlyExpense entry =
        [ (entryMonth entry, quantity)
        | (account, quantity) <-
            [(entry.entryTo, entry.entryQuantity), (entry.entryFrom, negate entry.entryQuantity)]
        , accountTypeOf account == Just Hledger.Expense
        ]

breakdownsMatchTimeline :: Property
breakdownsMatchTimeline =
    property $ do
        entries <- forAll genLedgerEntries
        depth <- forAll (Gen.element depths)
        let snapshot = typedSnapshot entries
        for_ (cashflowFigures snapshot EveryMonth depth).timeline $ \point -> do
            let selected = cashflowFiguresAt (Just point.period) snapshot EveryMonth depth
            sumQuantities selected.incomeBreakdownItems === point.positive
            sumQuantities selected.expenseBreakdownItems === point.negative

{- | Generated dates stay within the 24-month window, so no period may
legitimately drop out when an entry is added.
-}
flowChangesOnlyItsMonth :: Property
flowChangesOnlyItsMonth =
    property $ do
        entries <- forAll genLedgerEntries
        template <- forAll (Gen.element entries)
        flowType <- forAll (Gen.element [Hledger.Revenue, Hledger.Expense])
        account <- forAll (Gen.element (accountsOfTypes [flowType]))
        let added = template{entryTo = account, entryFrom = "assets:bank:checking"}
            change
                | flowType == Hledger.Revenue = (negate added.entryQuantity, 0)
                | otherwise = (0, added.entryQuantity)
        cover 15 "posted in another month" (entryMonth added /= monthKey added.entryDay)
        sides (added : entries)
            === withoutZero (Map.insertWith plus (entryMonth added) change (sides entries))
  where
    sides ledger =
        withoutZero . Map.fromList $
            [ (point.period, (point.positive, point.negative))
            | point <- (cashflowFigures (typedSnapshot ledger) EveryMonth Depth1).timeline
            ]
    withoutZero = Map.filter (/= (0, 0))
    plus (income, expenses) (income', expenses') = (income + income', expenses + expenses')

entryMonth :: LedgerEntry -> Text
entryMonth entry = monthKey (fromMaybe entry.entryDay entry.entryPostingDay)

{- | The salary guarantees one convertible flow; a cashflow in which nothing
converts is deliberately reported as unavailable instead.
-}
unpricedPostingIsLocal :: Property
unpricedPostingIsLocal =
    property $ do
        entries <- (salary :) <$> forAll genLedgerEntries
        template <- forAll (Gen.element entries)
        let unpriced =
                template
                    { entryCommodity = "ACRE"
                    , entryTo = "expenses:food"
                    , entryFrom = "assets:property:home"
                    }
            timelineOf ledger = (cashflowFigures (typedSnapshot ledger) EveryMonth Depth1).timeline
            amounts = fmap (\point -> (point.period, point.positive, point.negative, point.net))
            incomplete points =
                [point.period | point <- points, not (Set.null point.missing)]
        amounts (timelineOf (unpriced : entries)) === amounts (timelineOf entries)
        incomplete (timelineOf (unpriced : entries)) === [entryMonth unpriced]
  where
    salary =
        LedgerEntry
            { entryDay = fromGregorian 2023 6 15
            , entryPostingDay = Nothing
            , entryTo = "assets:bank:checking"
            , entryFrom = "income:salary"
            , entryQuantity = 100
            , entryCommodity = displayCommodity
            }

depths :: [DisplayDepth]
depths = [Depth1, Depth2, Depth3, Depth4]

incomeDepthInvariance :: Property
incomeDepthInvariance =
    property $ do
        snapshot <- forAll genSnapshot
        cadence <- forAll genCadence
        let totalAt depth =
                sumQuantities
                    (cashflowFigures snapshot cadence depth).incomeBreakdownItems
        for_ depths $ \depth ->
            totalAt depth === totalAt Depth1

expenseDepthInvariance :: Property
expenseDepthInvariance =
    property $ do
        snapshot <- forAll genSnapshot
        cadence <- forAll genCadence
        let totalAt depth =
                sumQuantities
                    (cashflowFigures snapshot cadence depth).expenseBreakdownItems
        for_ depths $ \depth ->
            totalAt depth === totalAt Depth1

cashflowFigures :: Snapshot -> Cadence -> DisplayDepth -> CashflowFigures
cashflowFigures = cashflowFiguresAt Nothing

cashflowFiguresAt :: Maybe Text -> Snapshot -> Cadence -> DisplayDepth -> CashflowFigures
cashflowFiguresAt period snapshot cadence depth =
    computeCashflow
        snapshot
        snapshot.transactions
        (lastEntryDay snapshot)
        cadence
        displayCommodity
        period
        period
        depth
        depth
