module Data.Formatting exposing
    ( compactValue
    , formatAxisValue
    , formatBalance
    , formatDecimalAxis
    , formatDecimalDisplay
    , formatFloatDisplay
    , formatFullAmount
    , formatFullBalance
    , formatFullValue
    , formatMaybeDecimalDisplay
    , formatPercentage
    , formatRatePercentage
    , formatRoundedBalance
    , periodDisplayName
    , shortPeriod
    , shortPeriodWithYear
    )

import Char
import Data.Calendar as Calendar
import Data.Decimal as Decimal exposing (Decimal)
import Data.Granularity exposing (Granularity(..))
import Data.Quantity as Quantity exposing (Quantity)
import Lib.Number as Number



-- COMMODITIES AND BALANCES


commodityDisplaySymbol : String -> String
commodityDisplaySymbol commodity =
    case commodity of
        "USD" ->
            "$"

        "INR" ->
            "₹"

        "EUR" ->
            "€"

        "GBP" ->
            "£"

        "JPY" ->
            "¥"

        "CNY" ->
            "¥"

        "BTC" ->
            "₿"

        "CAD" ->
            "CA$"

        "AUD" ->
            "AU$"

        "CHF" ->
            "Fr"

        _ ->
            commodity


formatBalance : Quantity -> String
formatBalance balance =
    let
        quantityStr =
            Decimal.toString (Quantity.quantity balance)

        quantityFloat =
            String.toFloat quantityStr
    in
    case quantityFloat of
        Just quantity ->
            formatAmountDisplay
                (commodityDisplaySymbol (Quantity.commodity balance))
                quantity

        Nothing ->
            commodityDisplaySymbol (Quantity.commodity balance) ++ " " ++ quantityStr



-- PERCENTAGES


formatPercentage : Decimal -> String
formatPercentage percentage =
    formatPercentageWithMultiplier 1 percentage


formatRatePercentage : Decimal -> String
formatRatePercentage rate =
    formatPercentageWithMultiplier 100 rate


formatPercentageWithMultiplier : Float -> Decimal -> String
formatPercentageWithMultiplier multiplier percentage =
    percentage
        |> Decimal.toString
        |> String.toFloat
        |> Maybe.map (\value -> Number.roundedString (value * multiplier) 2 ++ "%")
        |> Maybe.withDefault "—"



-- COMPACT AMOUNTS


formatAmountDisplay : String -> Float -> String
formatAmountDisplay symbol amount =
    let
        ( value, suffix ) =
            compactValue symbol (abs amount)
    in
    withSign (amount < 0) value (symbol ++ symbolSeparator symbol ++ value ++ suffix)


{-| A value that rounds away to nothing carries no sign, so there is no "-0.00".
-}
withSign : Bool -> String -> String -> String
withSign negative value rendered =
    if negative && String.any (\char -> char /= '0' && char /= '.') value then
        "-" ++ rendered

    else
        rendered


symbolSeparator : String -> String
symbolSeparator symbol =
    case String.right 1 symbol |> String.uncons of
        Just ( c, "" ) ->
            if Char.isAlpha c then
                " "

            else
                ""

        _ ->
            ""


compactValue : String -> Float -> ( String, String )
compactValue symbol amount =
    if amount > 0 && amount < 0.005 then
        ( smallValue amount, "" )

    else
        scaledValue { scale = 1, suffix = "", decimals = 2 } (compactScales symbol) amount


type alias Scale =
    { scale : Float
    , suffix : String
    , decimals : Int
    }


compactScales : String -> List Scale
compactScales symbol =
    if symbol == "₹" then
        [ Scale 1000 "K" 1, Scale 100000 "L" 1, Scale 10000000 "Cr" 1 ]

    else
        [ Scale 1000 "K" 1, Scale 1000000 "M" 1, Scale 1000000000 "B" 1 ]


{-| The scale is chosen by the rounded value, so 999,999 becomes "1.0M" and not
"1000.0K".
-}
scaledValue : Scale -> List Scale -> Float -> ( String, String )
scaledValue current larger amount =
    let
        value =
            Number.fixedRoundedString (amount / current.scale) current.decimals

        rounded =
            (String.toFloat value |> Maybe.withDefault 0) * current.scale
    in
    case larger of
        next :: rest ->
            if rounded >= next.scale then
                scaledValue next rest amount

            else
                ( value, current.suffix )

        [] ->
            ( value, current.suffix )


{-| Two significant digits for an amount that two decimals would show as zero.
-}
smallValue : Float -> String
smallValue amount =
    let
        places =
            ceiling (negate (logBase 10 amount)) + 1
    in
    if places > maximumDecimals then
        "0.00"

    else
        round (amount * toFloat (10 ^ places))
            |> String.fromInt
            |> String.padLeft places '0'
            |> trimFraction
            |> (++) "0."



-- FULL AMOUNTS


formatFullAmount : String -> Decimal -> String
formatFullAmount commodity amount =
    formatFullValue amount ++ " " ++ commodity


formatFullBalance : Quantity -> String
formatFullBalance =
    formatBalanceWith formatFullValue


{-| For converted amounts: their decimals come from a multiplication by a price
and say nothing about the ledger, so they are rounded to two.
-}
formatRoundedBalance : Quantity -> String
formatRoundedBalance =
    formatBalanceWith (roundedDecimal 2)


formatBalanceWith : (Decimal -> String) -> Quantity -> String
formatBalanceWith format balance =
    let
        symbol =
            commodityDisplaySymbol (Quantity.commodity balance)

        value =
            format (Quantity.quantity balance)
    in
    case String.uncons value of
        Just ( '-', digits ) ->
            "-" ++ symbol ++ symbolSeparator symbol ++ digits

        _ ->
            symbol ++ symbolSeparator symbol ++ value


{-| The most decimals ever shown: enough for the smallest unit of any currency
in use (1 wei is 10^-18 ETH).
-}
maximumDecimals : Int
maximumDecimals =
    18


{-| Every decimal the ledger holds, and at least two. Only a division, such as a
unit cost hledger inferred from a total, can produce more than
[`maximumDecimals`](#maximumDecimals); such a tail is noise and is cut to eight.
-}
formatFullValue : Decimal -> String
formatFullValue amount =
    let
        ( _, fraction ) =
            decimalParts (Decimal.toString amount)
    in
    if String.length fraction <= maximumDecimals then
        roundedDecimal maximumDecimals amount

    else
        roundedDecimal 8 amount


{-| Round to a number of decimals on the digits themselves, since a float would
lose some. A smaller amount keeps two significant digits instead of becoming
zero.
-}
roundedDecimal : Int -> Decimal -> String
roundedDecimal requestedPlaces amount =
    let
        raw =
            Decimal.toString amount

        ( whole, fraction ) =
            decimalParts raw

        leadingZeros =
            String.length fraction - String.length (dropLeadingZeros fraction)

        places =
            if
                String.all ((==) '0') whole
                    && leadingZeros
                    >= requestedPlaces
                    && leadingZeros
                    < maximumDecimals
            then
                leadingZeros + 2

            else
                requestedPlaces

        paddedFraction =
            String.padRight (places + 1) '0' fraction

        keptDigits =
            whole ++ String.left places paddedFraction

        roundedDigits =
            if String.slice places (places + 1) paddedFraction >= "5" then
                incrementDigits keptDigits

            else
                keptDigits

        value =
            String.dropRight places roundedDigits
                ++ "."
                ++ trimFraction (String.right places roundedDigits)
    in
    withSign (String.startsWith "-" raw) value value



-- DIGITS


decimalParts : String -> ( String, String )
decimalParts raw =
    let
        unsigned =
            if String.startsWith "-" raw then
                String.dropLeft 1 raw

            else
                raw
    in
    case String.split "." unsigned of
        [ whole, fraction ] ->
            ( whole, fraction )

        _ ->
            ( unsigned, "" )


dropLeadingZeros : String -> String
dropLeadingZeros digits =
    if String.startsWith "0" digits then
        dropLeadingZeros (String.dropLeft 1 digits)

    else
        digits


trimFraction : String -> String
trimFraction fraction =
    if String.length fraction > 2 && String.endsWith "0" fraction then
        trimFraction (String.dropRight 1 fraction)

    else
        fraction


incrementDigits : String -> String
incrementDigits digits =
    let
        increment digit ( result, carry ) =
            if not carry then
                ( digit :: result, False )

            else if digit == '9' then
                ( '0' :: result, True )

            else
                ( Char.fromCode (Char.toCode digit + 1) :: result, False )

        ( incremented, overflow ) =
            String.toList digits |> List.foldr increment ( [], True )
    in
    String.fromList
        (if overflow then
            '1' :: incremented

         else
            incremented
        )



-- COMMODITY AMOUNTS


formatDecimalDisplay : String -> Decimal -> String
formatDecimalDisplay commodity amount =
    formatAmountDisplay
        (commodityDisplaySymbol commodity)
        (Decimal.toFloat amount)


formatMaybeDecimalDisplay : String -> Maybe Decimal -> String
formatMaybeDecimalDisplay commodity value =
    value
        |> Maybe.map
            (Decimal.toFloat >> formatAmountDisplay (commodityDisplaySymbol commodity))
        |> Maybe.withDefault "—"


formatFloatDisplay : String -> Float -> String
formatFloatDisplay commodity amount =
    formatAmountDisplay (commodityDisplaySymbol commodity) amount



-- CHART AXES


formatAxisValue : String -> Float -> String
formatAxisValue commodity tick =
    let
        amount =
            axisAmount tick

        ( value, suffix ) =
            compactValue (commodityDisplaySymbol commodity) (abs amount)
    in
    withSign (amount < 0) value (value ++ suffix)


formatDecimalAxis : String -> Float -> String
formatDecimalAxis commodity =
    axisAmount >> formatAmountDisplay (commodityDisplaySymbol commodity)


{-| Ticks are computed in floating point, so the one at zero can be a tiny
number instead.
-}
axisAmount : Float -> Float
axisAmount tick =
    if abs tick < 1.0e-9 then
        0

    else
        tick



-- PERIODS


periodDisplayName : String -> String
periodDisplayName period =
    if String.length period == 7 then
        Calendar.periodLabel Monthly period

    else
        period


shortPeriod : String -> String
shortPeriod period =
    if String.length period == 7 then
        String.right 2 period

    else
        period


shortPeriodWithYear : String -> String
shortPeriodWithYear period =
    case String.split "-" period of
        [ year, month ] ->
            month ++ "/" ++ String.right 2 year

        _ ->
            period
