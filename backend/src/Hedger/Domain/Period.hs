module Hedger.Domain.Period (
    -- * Types
    Cadence (..),
    MonthOfYear,
    mkMonthOfYear,
    monthOfYearValue,
    ReportPeriod,
    reportPeriodKey,
    reportPeriodStart,
    reportPeriodEnd,

    -- * Calendar anchors and keys
    epoch,
    monthStart,
    monthKey,
    dayKey,
    monthPeriod,
    fiscalYearPeriod,
    periodContaining,
    periodsBetween,
    reportInterval,
    YearMonth,
    parseYearMonth,
    yearMonthParts,
    yearMonthStart,
    yearMonthMonth,

    -- * List helpers
    takeLast,
    maximumMaybe,
    minimumMaybe,
    lastMaybe,
    atIndex,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, addDays, addGregorianMonthsClip, fromGregorian, toGregorian)
import Numeric.Natural (Natural)
import Text.Read (readMaybe)

import Hledger.Data.Types qualified as Hledger

{- | How often the analytics and investment timelines report. A yearly timeline
cannot be asked for without saying when the year starts.
-}
data Cadence
    = EveryMonth
    | EveryFiscalYear MonthOfYear
    deriving stock (Eq, Show)

-- | A calendar month in @[1, 12]@.
newtype MonthOfYear = MonthOfYear Int
    deriving stock (Eq, Show)

mkMonthOfYear :: Int -> Maybe MonthOfYear
mkMonthOfYear value
    | value >= 1 && value <= 12 = Just (MonthOfYear value)
    | otherwise = Nothing

monthOfYearValue :: MonthOfYear -> Int
monthOfYearValue (MonthOfYear value) = value

-- | An inclusive reporting window identified by a stable textual key.
data ReportPeriod = ReportPeriod
    { key :: Text
    , start :: Day
    , end :: Day
    }

{- | Build a period whose interval is ordered: an end before the start is
clamped up to the start, so @start <= end@ holds for every value.
-}
mkReportPeriod :: Text -> Day -> Day -> ReportPeriod
mkReportPeriod key start end = ReportPeriod{key, start, end = max start end}

reportPeriodKey :: ReportPeriod -> Text
reportPeriodKey period = period.key

reportPeriodStart :: ReportPeriod -> Day
reportPeriodStart period = period.start

reportPeriodEnd :: ReportPeriod -> Day
reportPeriodEnd period = period.end

-- | The reference date used when a journal contributes no dates of its own.
epoch :: Day
epoch = fromGregorian 1970 1 1

monthStart :: Day -> Day
monthStart day =
    let (year, month, _) = toGregorian day
     in fromGregorian year month 1

monthKey :: Day -> Text
monthKey day =
    let (year, month, _) = toGregorian day
     in Text.pack (show year <> "-" <> pad2 month)

dayKey :: Day -> Text
dayKey = Text.pack . show

monthPeriod :: Day -> ReportPeriod
monthPeriod = periodContaining EveryMonth

-- | A fiscal year identified by its first month, as the activity report names it.
fiscalYearPeriod :: MonthOfYear -> Day -> ReportPeriod
fiscalYearPeriod startMonth day =
    let period = periodContaining (EveryFiscalYear startMonth) day
     in period{key = monthKey period.start}

{- | A fiscal year is keyed by the calendar year it starts in.

hledger cannot supply these periods: its @MonthAndDay@ interval starts at the
next such date instead of the one before.
-}
periodContaining :: Cadence -> Day -> ReportPeriod
periodContaining cadence day =
    case cadence of
        EveryMonth ->
            let start = monthStart day
             in mkReportPeriod (monthKey start) start (lastDayAfter 1 start)
        EveryFiscalYear startMonth ->
            let (year, month, _) = toGregorian day
                startYear = if month >= monthOfYearValue startMonth then year else year - 1
                start = fromGregorian startYear (monthOfYearValue startMonth) 1
             in mkReportPeriod (Text.pack (show startYear)) start (lastDayAfter 12 start)
  where
    lastDayAfter months = addDays (-1) . addGregorianMonthsClip months

-- | Every period from the one containing the first day to the one containing the last.
periodsBetween :: Cadence -> Day -> Day -> [ReportPeriod]
periodsBetween cadence first final =
    takeWhile
        ((<= final) . (.start))
        (iterate (periodContaining cadence . addDays 1 . (.end)) (periodContaining cadence first))

{- | The matching hledger interval for a report whose span starts with one of
these periods. hledger then counts whole years from that start.
-}
reportInterval :: Cadence -> Hledger.Interval
reportInterval = \case
    EveryMonth -> Hledger.Months 1
    EveryFiscalYear _ -> Hledger.Years 1

{- | A validated @YYYY-MM@. The constructor is not exported, so the month is
always in @[1, 12]@ and the text form is canonical.
-}
newtype YearMonth = YearMonth (Integer, Int)
    deriving stock (Eq, Ord, Show)

yearMonthParts :: YearMonth -> (Integer, Int)
yearMonthParts (YearMonth parts) = parts

-- | The first day of the represented month.
yearMonthStart :: YearMonth -> Day
yearMonthStart (YearMonth (year, month)) = fromGregorian year month 1

yearMonthMonth :: YearMonth -> Int
yearMonthMonth (YearMonth (_, month)) = month

parseYearMonth :: Text -> Maybe YearMonth
parseYearMonth raw =
    case Text.splitOn "-" raw of
        [yearText, monthText] -> do
            year <- readText yearText
            month <- readText monthText
            if month >= 1 && month <= 12 && raw == Text.pack (show year <> "-" <> pad2 month)
                then Just (YearMonth (year, month))
                else Nothing
        _ -> Nothing
  where
    readText :: (Read value) => Text -> Maybe value
    readText = readMaybe . Text.unpack

pad2 :: Int -> String
pad2 value =
    if value < 10
        then "0" <> show value
        else show value

takeLast :: Natural -> [value] -> [value]
takeLast count values =
    let requested = fromIntegral count :: Int
     in drop (length values - min requested (length values)) values

maximumMaybe :: (Ord value) => [value] -> Maybe value
maximumMaybe [] = Nothing
maximumMaybe values = Just (maximum values)

minimumMaybe :: (Ord value) => [value] -> Maybe value
minimumMaybe [] = Nothing
minimumMaybe values = Just (minimum values)

lastMaybe :: [value] -> Maybe value
lastMaybe [] = Nothing
lastMaybe values = Just (last values)

atIndex :: Int -> [value] -> Maybe value
atIndex index values
    | index < 0 = Nothing
    | otherwise =
        case drop index values of
            value : _ -> Just value
            [] -> Nothing
