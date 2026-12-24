{- | Cashflow-specific report construction. Keeping these report definitions
here lets the calculation and its component benchmarks exercise the same
hledger options.
-}
module Hedger.Domain.Internal.Cashflow (
    incomeExpensePeriodicReport,
    incomeGainPeriodicReport,
    expensePeriodicReport,
) where

import Data.Text (Text)
import Data.Time (Day)

import Hledger.Data.Types qualified as Hledger
import Hledger.Reports.MultiBalanceReport qualified as HledgerMultiBalance
import Hledger.Reports.ReportOptions qualified as HledgerReportOptions

import Hedger.Domain.Internal.Account (DisplayDepth (..))
import Hedger.Domain.Internal.PeriodReport (periodicBalanceReport)
import Hedger.Domain.Period (Cadence)
import Hedger.Domain.Snapshot (Snapshot)

{- | Both cashflow sides in a single report; 'Hedger.Domain.Internal.PeriodReport.reportSide'
splits it back apart. Deliberately unclipped, which that function's docs require.
-}
incomeExpensePeriodicReport ::
    Snapshot ->
    [Hledger.Transaction] ->
    Day ->
    Cadence ->
    Text ->
    HledgerMultiBalance.MultiBalanceReport
incomeExpensePeriodicReport snapshot transactions asOfDay cadence commodity =
    periodicBalanceReport
        snapshot
        transactions
        asOfDay
        cadence
        commodity
        [Hledger.Revenue, Hledger.Gain, Hledger.Expense]
        HledgerReportOptions.CalcChange
        HledgerReportOptions.PerPeriod
        Nothing

incomeGainPeriodicReport ::
    Snapshot ->
    [Hledger.Transaction] ->
    Day ->
    Cadence ->
    Text ->
    DisplayDepth ->
    HledgerMultiBalance.MultiBalanceReport
incomeGainPeriodicReport snapshot transactions asOfDay cadence commodity depth =
    periodicBalanceReport
        snapshot
        transactions
        asOfDay
        cadence
        commodity
        [Hledger.Revenue, Hledger.Gain]
        HledgerReportOptions.CalcChange
        HledgerReportOptions.PerPeriod
        (Just depth)

expensePeriodicReport ::
    Snapshot ->
    [Hledger.Transaction] ->
    Day ->
    Cadence ->
    Text ->
    DisplayDepth ->
    HledgerMultiBalance.MultiBalanceReport
expensePeriodicReport snapshot transactions asOfDay cadence commodity depth =
    periodicBalanceReport
        snapshot
        transactions
        asOfDay
        cadence
        commodity
        [Hledger.Expense]
        HledgerReportOptions.CalcChange
        HledgerReportOptions.PerPeriod
        (Just depth)
