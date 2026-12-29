{- | Net worth: the balance-sheet position (assets − liabilities) as a valued
stock, its trajectory over time, and how much of it was put in rather than gained.
-}
module Hedger.Domain.NetWorth (
    TimelinePoint (..),
    BreakdownItem (..),
    PerformancePoint (..),
    NetWorthFigures (..),
    computeNetWorth,
) where

import Data.Decimal (Decimal)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (Day)

import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.Account (DisplayDepth (..), negligibleIn)
import Hedger.Domain.Internal.NetWorth (assetLiabilityPeriodicReport, netInvestmentByDay)
import Hedger.Domain.Internal.PeriodReport (
    BreakdownItem (..),
    TimelinePoint (..),
    breakdownItemsFor,
    periodsWithData,
    reportMissing,
    reportPeriodsFrom,
    reportSide,
    reportTotals,
    selectedPeriod,
 )
import Hedger.Domain.Internal.Worth (
    Unknown (Unpriced),
    Worth,
    knownWorth,
    mkValuer,
    unknownsIn,
 )
import Hedger.Domain.Period (
    Cadence,
    ReportPeriod,
    reportPeriodEnd,
    reportPeriodKey,
    reportPeriodStart,
 )
import Hedger.Domain.Snapshot (Snapshot, postedThrough, throughDay)
import Hedger.Domain.Valuation (
    Conversion (..),
    conversionMissing,
    conversionValue,
 )

data PerformancePoint = PerformancePoint
    { period :: Text
    , startDate :: Day
    , netInvestment :: Decimal
    , netWorth :: Decimal
    , gainLoss :: Decimal
    }

data NetWorthFigures = NetWorthFigures
    { timeline :: [TimelinePoint]
    , performance :: [PerformancePoint]
    , incompletePeriods :: Int
    , selectedKey :: Maybe Text
    , assetsMissing :: Map Text (Set Text)
    -- ^ By period, the commodities that its asset total leaves out.
    , liabilitiesMissing :: Map Text (Set Text)
    , assetsBreakdownPeriod :: Text
    , assetsBreakdownItems :: [BreakdownItem]
    , liabilitiesBreakdownPeriod :: Text
    , liabilitiesBreakdownItems :: [BreakdownItem]
    , missing :: Set Text
    }

computeNetWorth ::
    Snapshot ->
    [Hledger.Transaction] ->
    Day ->
    Cadence ->
    Text ->
    Maybe Text ->
    Maybe Text ->
    DisplayDepth ->
    DisplayDepth ->
    NetWorthFigures
computeNetWorth
    snapshot
    matched
    asOfDay
    cadence
    commodity
    positiveReq
    negativeReq
    positiveDepth
    negativeDepth =
        NetWorthFigures
            { timeline = points
            , performance = mapMaybe conversionValue performanceResults
            , incompletePeriods =
                length (filter (not . Set.null . conversionMissing) performanceResults)
            , selectedKey = reportPeriodKey <$> selectedPeriod positiveReq dataPeriods
            , assetsMissing = missingByPeriod assetTotals
            , liabilitiesMissing = missingByPeriod liabilityTotals
            , assetsBreakdownPeriod = fst assetsBreakdown
            , assetsBreakdownItems = snd assetsBreakdown
            , liabilitiesBreakdownPeriod = fst liabilitiesBreakdown
            , liabilitiesBreakdownItems = snd liabilitiesBreakdown
            , missing = historyMissing <> performanceMissing
            }
      where
        posted = postedThrough asOfDay matched
        combinedReport = assetLiabilityPeriodicReport snapshot posted asOfDay cadence commodity
        assetSide = reportSide snapshot [Hledger.Asset, Hledger.Cash] combinedReport
        liabilitySide = reportSide snapshot [Hledger.Liability] combinedReport
        netInvestments =
            netInvestmentByDay snapshot (mkValuer (throughDay asOfDay snapshot) commodity) matched
        netInvestmentOn day = maybe mempty snd (Map.lookupLE (min asOfDay day) netInvestments)
        reportPeriods = reportPeriodsFrom cadence combinedReport
        dataPeriods = periodsWithData snapshot cadence posted reportPeriods
        dataPeriodKeys = Set.fromList (fmap reportPeriodKey dataPeriods)
        assetTotals = reportTotals commodity assetSide
        liabilityTotals = fmap (fmap negate) (reportTotals commodity liabilitySide)
        allPoints = zipWith3 netWorthPointFrom reportPeriods assetTotals liabilityTotals
        points = filter ((`Set.member` dataPeriodKeys) . (.period)) allPoints
        assetsBreakdown =
            breakdownItemsFor
                id
                (negligibleIn snapshot commodity)
                commodity
                positiveDepth
                (selectedPeriod positiveReq dataPeriods)
                reportPeriods
                assetSide
        liabilitiesBreakdown =
            breakdownItemsFor
                negate
                (negligibleIn snapshot commodity)
                commodity
                negativeDepth
                (selectedPeriod negativeReq dataPeriods)
                reportPeriods
                liabilitySide
        performanceResults =
            [ result
            | (period, result) <-
                zip reportPeriods (performanceFrom reportPeriods allPoints netInvestmentOn)
            , reportPeriodKey period `Set.member` dataPeriodKeys
            ]
        performanceMissing = Set.unions (fmap conversionMissing performanceResults)
        historyMissing = reportMissing commodity assetSide <> reportMissing commodity liabilitySide
        missingByPeriod totals =
            Map.fromList (zip (fmap reportPeriodKey reportPeriods) (fmap conversionMissing totals))

netWorthPointFrom ::
    ReportPeriod ->
    Conversion Decimal ->
    Conversion Decimal ->
    TimelinePoint
netWorthPointFrom period assetsResult liabilitiesResult =
    let assets = fromMaybe 0 (conversionValue assetsResult)
        liabilities = fromMaybe 0 (conversionValue liabilitiesResult)
     in TimelinePoint
            { period = reportPeriodKey period
            , startDate = reportPeriodStart period
            , positive = assets
            , negative = liabilities
            , net = assets - liabilities
            , missing = conversionMissing assetsResult <> conversionMissing liabilitiesResult
            }

performanceFrom ::
    [ReportPeriod] ->
    [TimelinePoint] ->
    (Day -> Worth) ->
    [Conversion PerformancePoint]
performanceFrom periods netWorthPoints netInvestmentOn =
    zipWith toPerformance periods netWorthPoints
  where
    toPerformance period worthPoint =
        case (NonEmpty.nonEmpty (Set.toList missing), knownWorth invested) of
            (Nothing, Just netInvestment) ->
                Converted
                    PerformancePoint
                        { period = reportPeriodKey period
                        , startDate = reportPeriodStart period
                        , netInvestment
                        , netWorth = worthPoint.net
                        , gainLoss = worthPoint.net - netInvestment
                        }
            (Just unconverted, _) -> Unconverted unconverted
            (Nothing, Nothing) -> NotApplicable
      where
        invested = netInvestmentOn (reportPeriodEnd period)
        missing = worthPoint.missing <> Set.fromList (unpricedIn invested)
    unpricedIn invested = [commodity | Unpriced commodity _ <- Set.toList (unknownsIn invested)]
