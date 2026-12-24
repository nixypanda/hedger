{- | Cashflow: income and expense flows per period (the movement side of the
ledger, as opposed to net worth's stock).
-}
module Hedger.Domain.Cashflow (
    TimelinePoint (..),
    BreakdownItem (..),
    CashflowFigures (..),
    computeCashflow,
) where

import Data.Decimal (Decimal)
import Data.List (zipWith4)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.Account (DisplayDepth (..))
import Hedger.Domain.Internal.Cashflow (incomeExpensePeriodicReport)
import Hedger.Domain.Internal.PeriodReport (
    BreakdownItem (..),
    TimelinePoint (..),
    breakdownItemsFor,
    periodsMissing,
    periodsWithData,
    reportPeriodsFrom,
    reportSide,
    reportTotals,
    selectedPeriod,
 )
import Hedger.Domain.Period (Granularity, ReportPeriod, reportPeriodKey, reportPeriodStart)
import Hedger.Domain.Snapshot (Snapshot (..))
import Hedger.Domain.Valuation (Conversion (..), conversionValue)

data CashflowFigures = CashflowFigures
    { timeline :: [TimelinePoint]
    , available :: Bool
    -- ^ False only when there are flows and none of them could be converted.
    , totalCount :: Int
    , filteredCount :: Int
    , incomeBreakdownPeriod :: Text
    , incomeBreakdownItems :: [BreakdownItem]
    , expenseBreakdownPeriod :: Text
    , expenseBreakdownItems :: [BreakdownItem]
    , missing :: Set Text
    }

computeCashflow ::
    Snapshot ->
    [Hledger.Transaction] ->
    Granularity ->
    Text ->
    Maybe Text ->
    Maybe Text ->
    DisplayDepth ->
    DisplayDepth ->
    CashflowFigures
computeCashflow
    snapshot
    matched
    granularity
    commodity
    positiveReq
    negativeReq
    positiveDepth
    negativeDepth =
        CashflowFigures
            { timeline = points
            , available = available
            , totalCount = length snapshot.transactions
            , filteredCount = length matched
            , incomeBreakdownPeriod = fst incomeBreakdown
            , incomeBreakdownItems = snd incomeBreakdown
            , expenseBreakdownPeriod = fst expenseBreakdown
            , expenseBreakdownItems = snd expenseBreakdown
            , missing = Set.unions periodMissing
            }
      where
        combinedReport = incomeExpensePeriodicReport snapshot matched granularity commodity
        incomeSide = reportSide snapshot.journal [Hledger.Revenue, Hledger.Gain] combinedReport
        expenseSide = reportSide snapshot.journal [Hledger.Expense] combinedReport
        reportPeriods = reportPeriodsFrom granularity combinedReport
        dataPeriods = periodsWithData granularity matched reportPeriods
        dataPeriodKeys = Set.fromList (fmap reportPeriodKey dataPeriods)
        incomeTotals = fmap (fmap negate) (reportTotals commodity incomeSide)
        expenseTotals = reportTotals commodity expenseSide
        periodMissing =
            zipWith
                (<>)
                (periodsMissing commodity incomeSide)
                (periodsMissing commodity expenseSide)
        dataPoints =
            filter
                ((`Set.member` dataPeriodKeys) . (.period))
                ( zipWith4
                    cashflowPointFrom
                    reportPeriods
                    incomeTotals
                    expenseTotals
                    periodMissing
                )
        available = null dataPoints || any hasConvertedFlow dataPoints
        points = if available then dataPoints else []
        incomeBreakdown =
            breakdownItemsFor
                negate
                commodity
                positiveDepth
                (selectedPeriod positiveReq dataPeriods)
                reportPeriods
                incomeSide
        expenseBreakdown =
            breakdownItemsFor
                id
                commodity
                negativeDepth
                (selectedPeriod negativeReq dataPeriods)
                reportPeriods
                expenseSide

-- | A period without missing commodities counts even when its flows are zero.
hasConvertedFlow :: TimelinePoint -> Bool
hasConvertedFlow point = Set.null point.missing || point.positive /= 0 || point.negative /= 0

cashflowPointFrom ::
    ReportPeriod ->
    Conversion Decimal ->
    Conversion Decimal ->
    Set Text ->
    TimelinePoint
cashflowPointFrom period incomeResult expenseResult missing =
    let income = fromMaybe 0 (conversionValue incomeResult)
        expenses = fromMaybe 0 (conversionValue expenseResult)
     in TimelinePoint
            { period = reportPeriodKey period
            , startDate = reportPeriodStart period
            , positive = income
            , negative = expenses
            , net = income - expenses
            , missing
            }
