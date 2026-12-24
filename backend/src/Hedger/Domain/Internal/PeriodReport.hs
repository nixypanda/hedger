{- | Shared period-report kernel: the hledger balance/flow report plumbing and
the line-item value objects used by the net-worth and cashflow calculations.
-}
module Hedger.Domain.Internal.PeriodReport (
    TimelinePoint (..),
    BreakdownItem (..),
    ReportSide (..),
    periodicBalanceReport,
    wholeReport,
    reportSide,
    reportPeriodsFrom,
    periodsWithData,
    reportTotals,
    reportMissing,
    periodsMissing,
    selectedPeriod,
    breakdownItemsFor,
) where

import Data.Decimal (Decimal)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (Day, addDays)

import Hledger.Data.Amount qualified as HledgerAmount
import Hledger.Data.Dates qualified as HledgerDates
import Hledger.Data.Period qualified as HledgerPeriod
import Hledger.Data.Types qualified as Hledger
import Hledger.Data.Valuation qualified as HledgerValuation
import Hledger.Query qualified as HledgerQuery
import Hledger.Reports.MultiBalanceReport qualified as HledgerMultiBalance
import Hledger.Reports.ReportOptions qualified as HledgerReportOptions
import Hledger.Reports.ReportTypes qualified as HledgerReportTypes

import Hedger.Domain.Account (DisplayDepth (..), atDepth, displayDepthValue)
import Hedger.Domain.Period (
    Cadence (..),
    ReportPeriod,
    atIndex,
    lastMaybe,
    periodContaining,
    periodsBetween,
    reportInterval,
    reportPeriodEnd,
    reportPeriodKey,
    reportPeriodStart,
    takeLast,
 )
import Hedger.Domain.Snapshot (
    Snapshot (..),
    accountTypeOf,
    postedOn,
    postedThrough,
    postingDays,
    throughDay,
 )
import Hedger.Domain.Valuation (
    Conversion (..),
    conversionFromMixed,
    conversionValue,
    exchangedValue,
    missingCommodities,
 )

-- * Line items

{- | One period of a two-sided report. Each side is signed in its own normal
direction, so a net refund or a liability in credit is negative and
@positive - negative == net@ always holds.
-}
data TimelinePoint = TimelinePoint
    { period :: Text
    , startDate :: Day
    , positive :: Decimal
    , negative :: Decimal
    , net :: Decimal
    , missing :: Set Text
    }

data BreakdownItem = BreakdownItem
    { account :: Text
    , quantity :: Decimal
    }

-- * Report sides

{- | The rows and per-column totals a calculation projects out of a periodic
report. A report built for one set of account types can use hledger's own totals
row; a consolidated report cannot, because hledger derives that row from the
root account's inclusive balance, which spans every side at once.
-}
data ReportSide = ReportSide
    { columns :: [Hledger.MixedAmount]
    , rows :: [HledgerMultiBalance.MultiBalanceReportRow]
    }

wholeReport :: HledgerMultiBalance.MultiBalanceReport -> ReportSide
wholeReport report = ReportSide{columns = report.prTotals.prrAmounts, rows = report.prRows}

{- | One side of a consolidated report, selected by account type.

hledger clips account names on the postings before it aggregates, so a row's
balance already includes everything beneath it and summing the retained rows is
exact at any depth. The consolidated report is nonetheless built unclipped: a
clipped name spanning both sides could not be attributed to either.
-}
reportSide ::
    Snapshot ->
    [Hledger.AccountType] ->
    HledgerMultiBalance.MultiBalanceReport ->
    ReportSide
reportSide snapshot accountTypes report =
    ReportSide{columns = columnSums (length report.prDates) kept, rows = kept}
  where
    kept = filter matchesType report.prRows
    matchesType row =
        maybe
            False
            (`elem` accountTypes)
            (accountTypeOf snapshot row.prrName.displayFull)

columnSums :: Int -> [HledgerMultiBalance.MultiBalanceReportRow] -> [Hledger.MixedAmount]
columnSums columnCount =
    List.foldl' (zipWith HledgerAmount.maPlus) (replicate columnCount HledgerAmount.nullmixedamt)
        . fmap (.prrAmounts)

-- * Building a report

periodicBalanceReport ::
    Snapshot ->
    [Hledger.Transaction] ->
    -- | Later postings and prices are left out.
    Day ->
    Cadence ->
    Text ->
    [Hledger.AccountType] ->
    HledgerReportOptions.BalanceCalculation ->
    HledgerReportOptions.BalanceAccumulation ->
    -- | Display depth to clip rows to; 'Nothing' leaves the report unclipped.
    Maybe DisplayDepth ->
    HledgerMultiBalance.MultiBalanceReport
periodicBalanceReport
    snapshot
    transactions
    asOfDay
    cadence
    commodity
    accountTypes
    calculation
    accumulation
    depth =
        HledgerMultiBalance.multiBalanceReport reportSpec reportedJournal
      where
        current = throughDay asOfDay snapshot
        posted = postedThrough asOfDay transactions
        reportPeriod = reportWindow snapshot cadence asOfDay posted
        -- A flow is worth what was exchanged at the time, a balance its market
        -- value. hledger values flows either at cost or at market, without a
        -- fallback, so flows are valued before they reach the report.
        (valuation, reportedTransactions) =
            case accumulation of
                HledgerReportOptions.PerPeriod ->
                    ( Nothing
                    , filter
                        (not . null . (.tpostings))
                        (fmap atExchangedValue posted)
                    )
                HledgerReportOptions.Cumulative ->
                    (Just (HledgerValuation.AtEnd (Just commodity)), posted)
                HledgerReportOptions.Historical ->
                    (Just (HledgerValuation.AtEnd (Just commodity)), posted)
        exchanged = exchangedValue current commodity
        -- Leaving out the other accounts, which the report would drop anyway,
        -- avoids copying the whole journal.
        atExchangedValue transaction =
            transaction
                { Hledger.tpostings =
                    [ posting
                        { Hledger.pamount =
                            exchanged (postedOn transaction posting) posting.pamount
                        }
                    | posting <- transaction.tpostings
                    , maybe False (`elem` accountTypes) (accountTypeOf snapshot posting.paccount)
                    ]
                }
        baseReportOptions =
            HledgerReportOptions.defreportopts
                { HledgerReportOptions.interval_ = reportInterval cadence
                , HledgerReportOptions.depth_ = Hledger.DepthSpec (displayDepthValue <$> depth) []
                , HledgerReportOptions.empty_ = True
                , HledgerReportOptions.balancecalc_ = calculation
                , HledgerReportOptions.balanceaccum_ = accumulation
                , HledgerReportOptions.accountlistmode_ = HledgerReportOptions.ALFlat
                }
        reportOptions =
            baseReportOptions
                { HledgerReportOptions.period_ = reportPeriod
                , HledgerReportOptions.value_ = valuation
                , HledgerReportOptions.conversionop_ =
                    Just HledgerValuation.NoConversionOp
                }
        reportSpec =
            HledgerReportOptions.defreportspec
                { HledgerReportOptions._rsReportOpts = reportOptions
                , HledgerReportOptions._rsDay = asOfDay
                , HledgerReportOptions._rsQuery =
                    HledgerQuery.And
                        [ HledgerQuery.Type accountTypes
                        , HledgerQuery.Date (HledgerPeriod.periodAsDateSpan reportPeriod)
                        ]
                }
        -- The final period can end after the as-of day, and a balance is valued
        -- at the end of its period. The journal holds no later price by then.
        reportedJournal = current.journal{Hledger.jtxns = reportedTransactions}

-- * Periods

{- | From the first posting to the as-of day: the last 24 months, or every year.
A reader who looks at years expects all of them.
-}
reportWindow :: Snapshot -> Cadence -> Day -> [Hledger.Transaction] -> Hledger.Period
reportWindow snapshot cadence asOfDay posted =
    case selectedPeriods of
        [] -> Hledger.PeriodAll
        first : rest ->
            Hledger.PeriodBetween
                (reportPeriodStart first)
                (addDays 1 (reportPeriodEnd (fromMaybe first (lastMaybe rest))))
  where
    firstDay = Set.lookupMin (postingDays snapshot posted)
    periods = maybe [] (\day -> periodsBetween cadence day asOfDay) firstDay
    selectedPeriods =
        case cadence of
            EveryMonth -> takeLast 24 periods
            EveryFiscalYear _ -> periods

reportPeriodsFrom :: Cadence -> HledgerMultiBalance.MultiBalanceReport -> [ReportPeriod]
reportPeriodsFrom cadence report =
    periodContaining cadence <$> mapMaybe HledgerDates.spanStart report.prDates

{- | The periods worth showing: years without a gap, but only the months with
postings, and always the last one, which contains the as-of day. There are none
when nothing is posted.

hledger buckets by posting date, which may differ from the transaction's.
Selecting months by transaction date would hide the bucket holding such a posting.
-}
periodsWithData :: Snapshot -> Cadence -> [Hledger.Transaction] -> [ReportPeriod] -> [ReportPeriod]
periodsWithData snapshot cadence transactions periods
    | Set.null days = []
    | otherwise =
        case cadence of
            EveryMonth ->
                let lastKey = reportPeriodKey <$> lastMaybe periods
                    isShown period =
                        Just (reportPeriodKey period) == lastKey || hasPosting period
                 in filter isShown periods
            EveryFiscalYear _ -> periods
  where
    days = postingDays snapshot transactions
    hasPosting period =
        maybe False (<= reportPeriodEnd period) (Set.lookupGE (reportPeriodStart period) days)

-- * Reading a report

reportTotals :: Text -> ReportSide -> [Conversion Decimal]
reportTotals commodity side = fmap (conversionFromMixed commodity) side.columns

reportMissing :: Text -> ReportSide -> Set Text
reportMissing commodity = Set.unions . periodsMissing commodity

{- | The unconverted commodities of each period. Rows are inspected as well as
the period's total because amounts that cancel in the total still leave
individual accounts unconverted.
-}
periodsMissing :: Text -> ReportSide -> [Set Text]
periodsMissing commodity side =
    List.foldl'
        (zipWith (<>))
        (missingFrom side.columns)
        (missingFrom . (.prrAmounts) <$> side.rows)
  where
    missingFrom = fmap (missingCommodities commodity)

selectedPeriod :: Maybe Text -> [ReportPeriod] -> Maybe ReportPeriod
selectedPeriod requested periods =
    case requested >>= (\key -> List.find ((== key) . reportPeriodKey) periods) of
        Just period -> Just period
        Nothing -> lastMaybe periods

{- | Ungrouped, depth-collapsed per-account totals for the selected period. The
top-N / \"Other\" grouping is a presentation concern applied downstream.
The normalization is identity for debit-normal sides and negation for
credit-normal sides; reversals must keep their opposite sign.
-}
breakdownItemsFor ::
    (Decimal -> Decimal) ->
    Decimal ->
    Text ->
    DisplayDepth ->
    Maybe ReportPeriod ->
    [ReportPeriod] ->
    ReportSide ->
    (Text, [BreakdownItem])
breakdownItemsFor normalize negligible commodity depth selected periods side =
    case selected of
        Nothing -> ("", [])
        Just period ->
            let periodIndex =
                    fromMaybe
                        0
                        (List.findIndex ((== reportPeriodKey period) . reportPeriodKey) periods)
                raw =
                    mapMaybe
                        ( \row -> do
                            amount <- atIndex periodIndex row.prrAmounts
                            quantity <- conversionValue (conversionFromMixed commodity amount)
                            if abs quantity < negligible
                                then Nothing
                                else
                                    Just
                                        BreakdownItem
                                            { account = row.prrName.displayFull
                                            , quantity = normalize quantity
                                            }
                        )
                        side.rows
                depthGrouped =
                    [ BreakdownItem{account, quantity}
                    | (account, quantity) <-
                        Map.toList
                            ( Map.fromListWith
                                (+)
                                [ (atDepth depth item.account, item.quantity)
                                | item <- raw
                                ]
                            )
                    ]
             in (reportPeriodKey period, filter ((>= negligible) . abs . (.quantity)) depthGrouped)
