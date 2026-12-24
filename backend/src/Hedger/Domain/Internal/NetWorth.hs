{- | Net-worth-specific report construction. Keeping these report definitions
here lets the calculation and its component benchmarks exercise the same
hledger options.
-}
module Hedger.Domain.Internal.NetWorth (
    assetLiabilityPeriodicReport,
    assetCashPeriodicReport,
    liabilityPeriodicReport,
    netInvestmentByDay,
    currentAssetCashBalance,
    currentLiabilityBalance,
) where

import Data.Decimal (Decimal)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Time (Day, addDays)

import Hledger.Data.Period qualified as HledgerPeriod
import Hledger.Data.Types qualified as Hledger
import Hledger.Data.Valuation qualified as HledgerValuation
import Hledger.Query qualified as HledgerQuery
import Hledger.Reports.BalanceReport qualified as HledgerBalance
import Hledger.Reports.MultiBalanceReport qualified as HledgerMultiBalance
import Hledger.Reports.ReportOptions qualified as HledgerReportOptions

import Hedger.Domain.Internal.Account (DisplayDepth (..))
import Hedger.Domain.Internal.PeriodReport (periodicBalanceReport)
import Hedger.Domain.Internal.Worth (Valuer, Worth, negateWorth, postingWorth)
import Hedger.Domain.Period (Cadence)
import Hedger.Domain.Snapshot (Snapshot (..), accountTypeOf, hasOwnPostingDates, postedOn)
import Hedger.Domain.Valuation (Conversion, conversionFromMixed, requireComplete)

{- | Assets, cash and liabilities in a single report; each side is selected out
of it afterwards by account type. Built unclipped so that summing a side's rows
still reproduces that side's totals.
-}
assetLiabilityPeriodicReport ::
    Snapshot ->
    [Hledger.Transaction] ->
    Day ->
    Cadence ->
    Text ->
    HledgerMultiBalance.MultiBalanceReport
assetLiabilityPeriodicReport snapshot transactions asOfDay cadence commodity =
    periodicBalanceReport
        snapshot
        transactions
        asOfDay
        cadence
        commodity
        [Hledger.Asset, Hledger.Cash, Hledger.Liability]
        HledgerReportOptions.CalcChange
        HledgerReportOptions.Historical
        Nothing

assetCashPeriodicReport ::
    Snapshot ->
    [Hledger.Transaction] ->
    Day ->
    Cadence ->
    Text ->
    DisplayDepth ->
    HledgerMultiBalance.MultiBalanceReport
assetCashPeriodicReport snapshot transactions asOfDay cadence commodity depth =
    periodicBalanceReport
        snapshot
        transactions
        asOfDay
        cadence
        commodity
        [Hledger.Asset, Hledger.Cash]
        HledgerReportOptions.CalcChange
        HledgerReportOptions.Historical
        (Just depth)

liabilityPeriodicReport ::
    Snapshot ->
    [Hledger.Transaction] ->
    Day ->
    Cadence ->
    Text ->
    DisplayDepth ->
    HledgerMultiBalance.MultiBalanceReport
liabilityPeriodicReport snapshot transactions asOfDay cadence commodity depth =
    periodicBalanceReport
        snapshot
        transactions
        asOfDay
        cadence
        commodity
        [Hledger.Liability]
        HledgerReportOptions.CalcChange
        HledgerReportOptions.Historical
        (Just depth)

{- | Everything the outside world has put into the household so far, from each day it
changed: opening balances and income less expenses, each at its worth on its own day.
What is owned may since have gained or lost value, but was not invested again.

An entry can post its legs on different days. Until the last one, only what it has
already moved in assets and debts counts, so that a payment on its way is no loss.
-}
netInvestmentByDay :: Snapshot -> Valuer -> [Hledger.Transaction] -> Map Day Worth
netInvestmentByDay snapshot valuer transactions =
    snd (Map.mapAccum (\old change -> let new = old <> change in (new, new)) mempty changes)
  where
    changes = Map.fromListWith (flip (<>)) (concatMap changesOf transactions)
    changesOf transaction
        | hasOwnPostingDates snapshot transaction = moved <> settlement
        | otherwise = fmap (transaction.tdate,) onceSettled
      where
        onceSettled = mapMaybe (invested transaction) transaction.tpostings
        moved =
            [ (postedOn transaction posting, worthOf transaction posting)
            | posting <- transaction.tpostings
            , isOwned posting.paccount
            ]
        settlement =
            [ (settledOn, change)
            | settledOn <-
                take 1 (List.sortOn Down (postedOn transaction <$> transaction.tpostings))
            , change <- fmap (negateWorth . snd) moved <> onceSettled
            ]
    invested transaction posting
        | isOwned posting.paccount =
            if isUnbalanced posting then Just (worthOf transaction posting) else Nothing
        | isUnbalanced posting || isLeftOut posting.paccount = Nothing
        | otherwise = Just (negateWorth (worthOf transaction posting))
    worthOf transaction posting = postingWorth valuer (postedOn transaction posting) posting
    isUnbalanced posting = posting.ptype == Hledger.VirtualPosting
    typeOf = accountTypeOf snapshot
    isOwned account =
        typeOf account `elem` fmap Just [Hledger.Asset, Hledger.Cash, Hledger.Liability]
    isLeftOut account = typeOf account `elem` fmap Just [Hledger.Conversion, Hledger.Gain]

currentAssetCashBalance ::
    Snapshot -> [Hledger.Transaction] -> Day -> Text -> Conversion Decimal
currentAssetCashBalance snapshot transactions day commodity =
    currentBalance snapshot transactions day commodity [Hledger.Asset, Hledger.Cash]

currentLiabilityBalance ::
    Snapshot -> [Hledger.Transaction] -> Day -> Text -> Conversion Decimal
currentLiabilityBalance snapshot transactions day commodity =
    fmap negate (currentBalance snapshot transactions day commodity [Hledger.Liability])

currentBalance ::
    Snapshot -> [Hledger.Transaction] -> Day -> Text -> [Hledger.AccountType] -> Conversion Decimal
currentBalance snapshot transactions day commodity accountTypes =
    let options =
            HledgerReportOptions.defreportopts
                { HledgerReportOptions.period_ = Hledger.PeriodTo (addDays 1 day)
                , HledgerReportOptions.value_ =
                    Just (HledgerValuation.AtDate day (Just commodity))
                , HledgerReportOptions.balanceaccum_ = HledgerReportOptions.Historical
                , HledgerReportOptions.accountlistmode_ = HledgerReportOptions.ALFlat
                }
        spec =
            HledgerReportOptions.defreportspec
                { HledgerReportOptions._rsReportOpts = options
                , HledgerReportOptions._rsDay = day
                , HledgerReportOptions._rsQuery =
                    HledgerQuery.And
                        [ HledgerQuery.Type accountTypes
                        , HledgerQuery.Date
                            ( HledgerPeriod.periodAsDateSpan
                                (Hledger.PeriodTo (addDays 1 day))
                            )
                        ]
                }
        filteredJournal = snapshot.journal{Hledger.jtxns = transactions}
        (_, total) = HledgerBalance.balanceReport spec filteredJournal
     in requireComplete (conversionFromMixed commodity total)
