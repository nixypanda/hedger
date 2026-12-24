module Hedger.Domain.InvestmentPerformance (
    -- * Value objects
    InvestmentCompleteness (..),
    InvestmentSummary,
    isInvested,
    summaryMarketValue,
    summaryPurchaseCost,
    summaryRetainedIncome,
    summaryGainLoss,
    summaryAttributedIncome,
    summaryRealisedGain,
    summaryFees,
    summaryNetContribution,
    summaryTotalProfit,
    summaryXirr,
    summaryWarnings,
    summaryCompleteness,
    InvestmentWarning (..),
    WarningKind (..),
    InvestmentRow (..),
    InvestmentPerformanceContext,

    -- * Performance calculation
    prepareInvestmentPerformance,
    summaryAtPrepared,
    summariesAtPrepared,
    summaryRowsAt,

    -- * Ledger policies and derivations
    validateScope,
    investmentAccountsAt,
    childrenOf,
    firstInvestmentDay,
    reportPeriods,
) where

import Hedger.Domain.Internal.InvestmentPerformance
