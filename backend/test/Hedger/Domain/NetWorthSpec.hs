module Hedger.Domain.NetWorthSpec (
    netWorthSpec,
) where

import Data.Decimal (Decimal)
import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (Day, addGregorianMonthsClip, fromGregorian)
import Hedgehog (Gen, Property, cover, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

import Hledger.Data.Amount (mixed, num)
import Hledger.Data.Posting (nullposting)
import Hledger.Data.Transaction (nulltransaction, txnTieKnot)
import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.Account (DisplayDepth (..))
import Hedger.Domain.Cashflow (CashflowFigures (..), computeCashflow)
import Hedger.Domain.NetWorth (
    NetWorthFigures (..),
    PerformancePoint (..),
    TimelinePoint (..),
    computeNetWorth,
 )
import Hedger.Domain.Period (Cadence (..), lastMaybe)
import Hedger.Domain.Snapshot (Snapshot (..), mkSnapshot)
import Hedger.Generators (
    LedgerEntry (..),
    accountsOfTypes,
    displayCommodity,
    equityAccount,
    genCadence,
    genFiscalStart,
    genLedgerEntries,
    genPriceDirective,
    genSnapshot,
    pricedSnapshot,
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
        , testGroup
            "net investment and gain"
            [ testProperty
                "a repaid foreign loan leaves a gain or loss, not an investment"
                repaidLoanIsNotInvested
            , testProperty
                "a later price moves the gain, not the investment"
                laterPriceIsGain
            , testProperty
                "a foreign salary is worth its written cost, else its rate that day"
                foreignSalaryKeepsItsWorth
            , testProperty
                "legs dated apart create no gain in between"
                legsDatedApartAreNoGain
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

repaidLoanIsNotInvested :: Property
repaidLoanIsNotInvested =
    property $ do
        entries <- forAll genLedgerEntries
        amount <- forAll genWhole
        (taken, repaid) <- forAll ((,) <$> genRate <*> genRate)
        cover 50 "the rate moved" (taken /= repaid)
        let borrowing =
                [ foreignLeg march "liabilities:loan:home" (negate amount) Nothing
                , domesticLeg march "assets:bank:checking" (amount * taken)
                ]
            repayment =
                [ foreignLeg may "liabilities:loan:home" amount Nothing
                , domesticLeg may "assets:bank:checking" (negate (amount * repaid))
                ]
            withLoan = extended [(march, taken), (may, repaid)] entries [borrowing, repayment]
            (invested, gain) = investmentAndGain end (extended [] entries [])
        investmentAndGain end withLoan === (invested, gain + amount * (taken - repaid))

laterPriceIsGain :: Property
laterPriceIsGain =
    property $ do
        entries <- forAll genLedgerEntries
        units <- forAll genWhole
        (cost, price) <- forAll ((,) <$> genRate <*> genRate)
        let purchase =
                [ foreignLeg march "assets:property:home" units (Just cost)
                , domesticLeg march "assets:bank:checking" (negate (units * cost))
                ]
            pricedAt prices = investmentAndGain end (extended prices entries [purchase])
            (invested, gain) = pricedAt [(march, cost)]
        pricedAt [(march, cost), (may, price)]
            === (invested, gain + units * (price - cost))

foreignSalaryKeepsItsWorth :: Property
foreignSalaryKeepsItsWorth =
    property $ do
        entries <- forAll genLedgerEntries
        amount <- forAll genWhole
        (rate, later) <- forAll ((,) <$> genRate <*> genRate)
        written <- forAll (Gen.maybe genRate)
        let salary =
                [ foreignLeg march "assets:bank:checking" amount written
                , foreignLeg march "income:salary" (negate amount) written
                ]
            worth = fromMaybe rate written
            (invested, gain) = investmentAndGain end (extended [] entries [])
        investmentAndGain end (extended [(march, rate), (may, later)] entries [salary])
            === (invested + amount * worth, gain + amount * (later - worth))

legsDatedApartAreNoGain :: Property
legsDatedApartAreNoGain =
    property $ do
        entries <- forAll genLedgerEntries
        units <- forAll genWhole
        cost <- forAll genRate
        to <- forAll (Gen.element ["assets:property:home", "liabilities:card", "expenses:food"])
        from <-
            forAll $
                Gen.element ["assets:bank:checking", "liabilities:loan:home", "income:salary"]
        (first, second) <- forAll (Gen.element [(march, may), (may, march)])
        let legs =
                [ foreignLeg first to units (Just cost)
                , domesticLeg second from (negate (units * cost))
                ]
            gainWith transactions =
                snd (investmentAndGain april (extended [(january, cost)] entries transactions))
        gainWith [legs] === gainWith []

-- | Net investment and gain at the end of the timeline for an as-of day.
investmentAndGain :: Day -> Snapshot -> (Decimal, Decimal)
investmentAndGain day snapshot =
    maybe (0, 0) (\point -> (point.netInvestment, point.gainLoss)) (lastMaybe figures.performance)
  where
    figures =
        computeNetWorth
            snapshot
            snapshot.transactions
            day
            EveryMonth
            displayCommodity
            Nothing
            Nothing
            Depth1
            Depth1

extended :: [(Day, Decimal)] -> [LedgerEntry] -> [[Hledger.Posting]] -> Snapshot
extended rates entries added =
    mkSnapshot
        base.journal{Hledger.jtxns = base.journal.jtxns <> fmap transaction added}
        "md5:extended"
  where
    base = pricedSnapshot (uncurry (`genPriceDirective` foreignCommodity) <$> rates) entries
    transaction postings =
        txnTieKnot nulltransaction{Hledger.tdate = march, Hledger.tpostings = postings}

foreignCommodity :: Text
foreignCommodity = "EUR"

foreignLeg :: Day -> Text -> Decimal -> Maybe Decimal -> Hledger.Posting
foreignLeg day account quantity cost =
    leg day account $
        (num quantity)
            { Hledger.acommodity = foreignCommodity
            , Hledger.acost = Hledger.UnitCost . domestic <$> cost
            }

domesticLeg :: Day -> Text -> Decimal -> Hledger.Posting
domesticLeg day account = leg day account . domestic

domestic :: Decimal -> Hledger.Amount
domestic quantity = (num quantity){Hledger.acommodity = displayCommodity}

leg :: Day -> Text -> Hledger.Amount -> Hledger.Posting
leg day account amount =
    nullposting
        { Hledger.paccount = account
        , Hledger.pdate = Just day
        , Hledger.pamount = mixed [amount]
        }

genWhole, genRate :: Gen Decimal
genWhole = fromInteger <$> Gen.integral (Range.linear 1 1000)
genRate = fromInteger <$> Gen.integral (Range.linear 1 9)

january, march, april, may, end :: Day
january = fromGregorian 2023 1 1
march = fromGregorian 2024 3 10
april = fromGregorian 2024 4 20
may = fromGregorian 2024 5 10
end = fromGregorian 2025 12 31
