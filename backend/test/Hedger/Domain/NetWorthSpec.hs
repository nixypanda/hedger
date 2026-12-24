module Hedger.Domain.NetWorthSpec (
    netWorthSpec,
) where

import Data.Foldable (for_)
import Data.Text (Text)
import Data.Time (addGregorianMonthsClip)
import Hedgehog (Property, cover, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.Account (DisplayDepth (..))
import Hedger.Domain.Cashflow (CashflowFigures (..), computeCashflow)
import Hedger.Domain.NetWorth (
    NetWorthFigures (..),
    TimelinePoint (..),
    computeNetWorth,
 )
import Hedger.Domain.Period (Cadence (..), lastMaybe)
import Hedger.Domain.Snapshot (Snapshot (..))
import Hedger.Generators (
    LedgerEntry (..),
    accountsOfTypes,
    displayCommodity,
    equityAccount,
    genCadence,
    genFiscalStart,
    genLedgerEntries,
    genSnapshot,
    typedSnapshot,
 )
import Hedger.TestHelpers (lastEntryDay, sumQuantities)

netWorthSpec :: TestTree
netWorthSpec =
    testGroup
        "net worth"
        [ testGroup
            "net worth conservation"
            [ testProperty
                "asset breakdown magnitude is invariant under display depth"
                assetsDepthInvariance
            , testProperty
                "liability breakdown magnitude is invariant under display depth"
                liabilitiesDepthInvariance
            , testProperty
                "an asset or liability posting against equity moves net worth by its quantity"
                postingMovesNetWorth
            , testProperty
                "each breakdown sums to its side of the timeline"
                breakdownsMatchTimeline
            , testProperty
                "without equity postings, net worth changes by each month's cashflow"
                netWorthStepsAreCashflow
            , testProperty
                "a fiscal year ends with the balances of its last month"
                yearEndsWithItsLastMonth
            ]
        ]

postingMovesNetWorth :: Property
postingMovesNetWorth =
    property $ do
        entries <- forAll genLedgerEntries
        template <- forAll (Gen.element entries)
        account <-
            forAll . Gen.element $
                accountsOfTypes [Hledger.Asset, Hledger.Cash, Hledger.Liability]
        cadence <- forAll genCadence
        let added = template{entryTo = account, entryFrom = equityAccount}
            netWorthOf ledger =
                (netWorthFigures (typedSnapshot ledger) cadence Depth1).currentNetWorth
        netWorthOf (added : entries) === fmap (+ added.entryQuantity) (netWorthOf entries)

breakdownsMatchTimeline :: Property
breakdownsMatchTimeline =
    property $ do
        entries <- forAll genLedgerEntries
        cadence <- forAll genCadence
        depth <- forAll (Gen.element depths)
        let snapshot = typedSnapshot entries
        for_ (netWorthFigures snapshot cadence depth).timeline $ \point -> do
            let selected = netWorthFiguresAt (Just point.period) snapshot cadence depth
            sumQuantities selected.assetsBreakdownItems === point.positive
            sumQuantities selected.liabilitiesBreakdownItems === point.negative

netWorthStepsAreCashflow :: Property
netWorthStepsAreCashflow =
    property $ do
        entries <- forAll (Gen.filter (not . null) (filter withoutEquity <$> genLedgerEntries))
        let snapshot = typedSnapshot entries
            worths = (.net) <$> (netWorthFigures snapshot EveryMonth Depth1).timeline
            flows = (.net) <$> (monthlyCashflow snapshot).timeline
        cover 30 "several months" (length worths > 2)
        zipWith (-) worths (0 : worths) === flows
  where
    withoutEquity entry = equityAccount `notElem` [entry.entryTo, entry.entryFrom]
    monthlyCashflow snapshot =
        computeCashflow
            snapshot
            snapshot.transactions
            (lastEntryDay snapshot)
            EveryMonth
            displayCommodity
            Nothing
            Nothing
            Depth1
            Depth1

yearEndsWithItsLastMonth :: Property
yearEndsWithItsLastMonth =
    property $ do
        entries <- forAll genLedgerEntries
        fiscalStart <- forAll genFiscalStart
        let snapshot = typedSnapshot entries
            months = (netWorthFigures snapshot EveryMonth Depth1).timeline
            years = (netWorthFigures snapshot (EveryFiscalYear fiscalStart) Depth1).timeline
            lastMonthOf year =
                lastMaybe (filter ((< nextYear year) . (.startDate)) months)
        cover 10 "several years" (length years > 1)
        for_ years $ \year ->
            Just (balances year) === fmap balances (lastMonthOf year)
  where
    nextYear year = addGregorianMonthsClip 12 year.startDate
    balances point = (point.positive, point.negative, point.net)

depths :: [DisplayDepth]
depths = [Depth1, Depth2, Depth3, Depth4]

assetsDepthInvariance :: Property
assetsDepthInvariance =
    property $ do
        snapshot <- forAll genSnapshot
        cadence <- forAll genCadence
        let totalAt depth =
                sumQuantities
                    (netWorthFigures snapshot cadence depth).assetsBreakdownItems
        for_ depths $ \depth ->
            totalAt depth === totalAt Depth1

liabilitiesDepthInvariance :: Property
liabilitiesDepthInvariance =
    property $ do
        snapshot <- forAll genSnapshot
        cadence <- forAll genCadence
        let totalAt depth =
                sumQuantities
                    (netWorthFigures snapshot cadence depth).liabilitiesBreakdownItems
        for_ depths $ \depth ->
            totalAt depth === totalAt Depth1

netWorthFigures :: Snapshot -> Cadence -> DisplayDepth -> NetWorthFigures
netWorthFigures = netWorthFiguresAt Nothing

netWorthFiguresAt :: Maybe Text -> Snapshot -> Cadence -> DisplayDepth -> NetWorthFigures
netWorthFiguresAt period snapshot cadence depth =
    computeNetWorth
        snapshot
        snapshot.transactions
        (lastEntryDay snapshot)
        cadence
        displayCommodity
        period
        period
        depth
        depth
