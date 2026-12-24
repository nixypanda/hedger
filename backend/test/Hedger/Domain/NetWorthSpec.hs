module Hedger.Domain.NetWorthSpec (
    netWorthSpec,
) where

import Data.Foldable (for_)
import Data.Text (Text)
import Hedgehog (Gen, Property, cover, forAll, property, (===))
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
import Hedger.Domain.Period (Granularity (..))
import Hedger.Domain.Snapshot (Snapshot (..))
import Hedger.Generators (
    LedgerEntry (..),
    accountsOfTypes,
    displayCommodity,
    equityAccount,
    genLedgerEntries,
    genSnapshot,
    typedSnapshot,
 )
import Hedger.TestHelpers (sumQuantities)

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
        granularity <- forAll genGranularity
        let added = template{entryTo = account, entryFrom = equityAccount}
            netWorthOf ledger =
                (netWorthFigures (typedSnapshot ledger) granularity Depth1).currentNetWorth
        netWorthOf (added : entries) === fmap (+ added.entryQuantity) (netWorthOf entries)

breakdownsMatchTimeline :: Property
breakdownsMatchTimeline =
    property $ do
        entries <- forAll genLedgerEntries
        granularity <- forAll genGranularity
        depth <- forAll (Gen.element depths)
        let snapshot = typedSnapshot entries
        for_ (netWorthFigures snapshot granularity depth).timeline $ \point -> do
            let selected = netWorthFiguresAt (Just point.period) snapshot granularity depth
            sumQuantities selected.assetsBreakdownItems === point.positive
            sumQuantities selected.liabilitiesBreakdownItems === point.negative

netWorthStepsAreCashflow :: Property
netWorthStepsAreCashflow =
    property $ do
        entries <- forAll (Gen.filter (not . null) (filter withoutEquity <$> genLedgerEntries))
        let snapshot = typedSnapshot entries
            worths = (.net) <$> (netWorthFigures snapshot Monthly Depth1).timeline
            flows = (.net) <$> (monthlyCashflow snapshot).timeline
        cover 30 "several months" (length worths > 2)
        zipWith (-) worths (0 : worths) === flows
  where
    withoutEquity entry = equityAccount `notElem` [entry.entryTo, entry.entryFrom]
    monthlyCashflow snapshot =
        computeCashflow
            snapshot
            snapshot.transactions
            Monthly
            displayCommodity
            Nothing
            Nothing
            Depth1
            Depth1

depths :: [DisplayDepth]
depths = [Depth1, Depth2, Depth3, Depth4]

genGranularity :: Gen Granularity
genGranularity = Gen.element [Monthly, Yearly]

assetsDepthInvariance :: Property
assetsDepthInvariance =
    property $ do
        snapshot <- forAll genSnapshot
        granularity <- forAll genGranularity
        let totalAt depth =
                sumQuantities
                    (netWorthFigures snapshot granularity depth).assetsBreakdownItems
        for_ depths $ \depth ->
            totalAt depth === totalAt Depth1

liabilitiesDepthInvariance :: Property
liabilitiesDepthInvariance =
    property $ do
        snapshot <- forAll genSnapshot
        granularity <- forAll genGranularity
        let totalAt depth =
                sumQuantities
                    (netWorthFigures snapshot granularity depth).liabilitiesBreakdownItems
        for_ depths $ \depth ->
            totalAt depth === totalAt Depth1

netWorthFigures :: Snapshot -> Granularity -> DisplayDepth -> NetWorthFigures
netWorthFigures = netWorthFiguresAt Nothing

netWorthFiguresAt :: Maybe Text -> Snapshot -> Granularity -> DisplayDepth -> NetWorthFigures
netWorthFiguresAt period snapshot granularity depth =
    computeNetWorth
        snapshot
        snapshot.transactions
        granularity
        displayCommodity
        period
        period
        depth
        depth
