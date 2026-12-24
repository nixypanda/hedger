module PeriodLabelTest exposing (suite)

import Data.Date exposing (Date(..))
import Data.PeriodLabel as PeriodLabel
import Expect
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "period labels"
        [ test "a fiscal year names both calendar years" <|
            \_ -> yearFrom 4 (Just ( 2025, 3, 31 )) |> Expect.equal "2024-25"
        , test "a calendar year is one number" <|
            \_ -> yearFrom 1 (Just ( 2024, 12, 31 )) |> Expect.equal "2024"
        , test "a year is to date until its last day" <|
            \_ -> yearFrom 4 (Just ( 2025, 3, 30 )) |> Expect.equal "2024-25 to date"
        , test "a year without a reporting date is not to date" <|
            \_ -> yearFrom 4 Nothing |> Expect.equal "2024-25"
        ]


yearFrom : Int -> Maybe ( Int, Int, Int ) -> String
yearFrom startMonth asOf =
    PeriodLabel.title (Maybe.map date asOf)
        { period = "2024", startDate = date ( 2024, startMonth, 1 ) }


date : ( Int, Int, Int ) -> Date
date ( year, month, day ) =
    Date { year = year, month = month, day = day }
