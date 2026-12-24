module Data.PeriodLabel exposing
    ( isYear
    , tick
    , tickWithYear
    , title
    , yearTitle
    )

import Data.Calendar as Calendar
import Data.Date as Date exposing (Date)
import Data.Formatting as Formatting
import Data.Time as Time exposing (Month(..))


type alias Point a =
    { a | period : String, startDate : Date }


tick : Point a -> String
tick point =
    if isYear point then
        yearName (Time.monthFromDate point.startDate)

    else
        Formatting.shortPeriod point.period


tickWithYear : Point a -> String
tickWithYear point =
    if isYear point then
        yearName (Time.monthFromDate point.startDate)

    else
        Formatting.shortPeriodWithYear point.period


title : Maybe Date -> Point a -> String
title asOf point =
    if isYear point then
        yearTitle asOf (Time.monthFromDate point.startDate)

    else
        Formatting.periodDisplayName point.period


{-| The name of the year that starts in the given month, which still has days to
come when the figures only reach as far as `asOf`.
-}
yearTitle : Maybe Date -> Month -> String
yearTitle asOf start =
    case asOf of
        Just day ->
            if Date.toString day < lastDay start then
                yearName start ++ " to date"

            else
                yearName start

        Nothing ->
            yearName start


yearName : Month -> String
yearName (Month { year, month }) =
    if month == 1 then
        String.fromInt year

    else
        String.fromInt year ++ "-" ++ String.right 2 (String.fromInt (year + 1))


lastDay : Month -> String
lastDay start =
    let
        (Month last) =
            Time.shiftMonth 11 start
    in
    Time.monthToString (Month last)
        ++ "-"
        ++ String.fromInt (Calendar.daysInMonth last.year last.month)


isYear : Point a -> Bool
isYear point =
    String.length point.period == 4
