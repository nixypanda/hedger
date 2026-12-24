module FormattingLawsTest exposing (suite)

import Data.Decimal as Decimal exposing (Decimal)
import Data.Formatting as Formatting
import Expect
import Fuzz exposing (Fuzzer)
import Test exposing (Test, describe, fuzz, fuzz2)


{-| Laws that hold for every amount, whatever its size or precision. Quantities
carry up to eight decimals, as fund units and crypto holdings do.
-}
suite : Test
suite =
    describe "amount formatting laws"
        [ fuzz decimalFuzzer "a full amount keeps its exact value" <|
            \amount ->
                Formatting.formatFullValue amount
                    |> canonical
                    |> Expect.equal (canonical (Decimal.toString amount))
        , fuzz decimalFuzzer "a full amount shows at least two decimals" <|
            \amount ->
                Formatting.formatFullValue amount
                    |> fractionDigits
                    |> Expect.atLeast 2
        , fuzz2 commodityFuzzer decimalFuzzer "a compact amount is zero only when the amount is" <|
            \commodity amount ->
                Formatting.formatDecimalDisplay commodity amount
                    |> showsZero
                    |> Expect.equal (Decimal.toFloat amount == 0)
        , fuzz2 commodityFuzzer decimalFuzzer "a compact amount keeps its sign" <|
            \commodity amount ->
                Formatting.formatDecimalDisplay commodity amount
                    |> String.startsWith "-"
                    |> Expect.equal (Decimal.toFloat amount < 0)
        , fuzz2 commodityFuzzer decimalFuzzer "a compact amount never uses exponent notation" <|
            \commodity amount ->
                Formatting.formatDecimalDisplay commodity amount
                    |> String.contains "e-"
                    |> Expect.equal False
        , fuzz2 symbolFuzzer largeFuzzer "a compact amount stays within its unit" <|
            \symbol amount ->
                let
                    ( _, suffix ) =
                        Formatting.compactValue symbol amount
                in
                compactNumber symbol amount
                    |> Expect.all [ Expect.atLeast 1, Expect.lessThan (unitLimit symbol suffix) ]
        , fuzz2 symbolFuzzer largeFuzzer "a compact amount reads back closely" <|
            \symbol amount ->
                let
                    ( _, suffix ) =
                        Formatting.compactValue symbol amount
                in
                (compactNumber symbol amount * unitSize suffix)
                    |> Expect.within (Expect.Relative 0.051) amount
        ]


unitLimit : String -> String -> Float
unitLimit symbol suffix =
    if suffix == "Cr" then
        1 / 0

    else if symbol == "₹" && suffix /= "" then
        100

    else
        1000


unitSize : String -> Float
unitSize suffix =
    case suffix of
        "K" ->
            1000

        "L" ->
            100000

        "M" ->
            1000000

        "Cr" ->
            10000000

        "B" ->
            1000000000

        _ ->
            1


compactNumber : String -> Float -> Float
compactNumber symbol amount =
    Formatting.compactValue symbol amount
        |> Tuple.first
        |> String.toFloat
        |> Maybe.withDefault 0


symbolFuzzer : Fuzzer String
symbolFuzzer =
    Fuzz.oneOfValues [ "$", "₹" ]


commodityFuzzer : Fuzzer String
commodityFuzzer =
    Fuzz.oneOfValues [ "INR", "USD", "BTC", "FUND" ]


decimalFuzzer : Fuzzer Decimal
decimalFuzzer =
    Fuzz.map3 toDecimal
        Fuzz.bool
        (Fuzz.oneOf [ Fuzz.constant 0, Fuzz.intRange 0 1000000 ])
        fractionFuzzer


{-| Leading zeros are drawn separately; otherwise amounts too small for two
decimals would hardly ever occur.
-}
fractionFuzzer : Fuzzer (List Int)
fractionFuzzer =
    Fuzz.map2 (\zeros digits -> List.take 8 (List.repeat zeros 0 ++ digits))
        (Fuzz.intRange 0 7)
        (Fuzz.listOfLengthBetween 0 4 (Fuzz.intRange 0 9))


toDecimal : Bool -> Int -> List Int -> Decimal
toDecimal negative whole fraction =
    (if negative then
        "-"

     else
        ""
    )
        ++ String.fromInt whole
        ++ (if List.isEmpty fraction then
                ""

            else
                "." ++ String.concat (List.map String.fromInt fraction)
           )
        |> Decimal.fromString
        |> Result.withDefault Decimal.zero


{-| Stays below a trillion, beyond which there is no larger unit to move to.
-}
largeFuzzer : Fuzzer Float
largeFuzzer =
    Fuzz.oneOf
        [ Fuzz.floatRange 1 990000000000
        , Fuzz.map2 (\power below -> toFloat (10 ^ power) * (1 - toFloat below / 1000000))
            (Fuzz.oneOfValues [ 3, 5, 6, 7, 9 ])
            (Fuzz.intRange 1 60)
        ]


{-| The value with sign and insignificant zeros normalised, compared as text so
that the check does not go through floating point.
-}
canonical : String -> String
canonical raw =
    let
        unsigned =
            String.replace "-" "" raw

        ( whole, fraction ) =
            case String.split "." unsigned of
                [ integer, decimals ] ->
                    ( integer, dropTrailingZeros decimals )

                _ ->
                    ( unsigned, "" )

        digits =
            whole ++ "." ++ fraction
    in
    if String.startsWith "-" raw && String.any (\digit -> digit >= '1' && digit <= '9') digits then
        "-" ++ digits

    else
        digits


dropTrailingZeros : String -> String
dropTrailingZeros digits =
    if String.endsWith "0" digits then
        dropTrailingZeros (String.dropRight 1 digits)

    else
        digits


fractionDigits : String -> Int
fractionDigits shown =
    case String.split "." shown of
        [ _, fraction ] ->
            String.length fraction

        _ ->
            0


showsZero : String -> Bool
showsZero shown =
    not (String.any (\digit -> digit >= '1' && digit <= '9') shown)
