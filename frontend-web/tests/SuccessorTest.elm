module SuccessorTest exposing (suite)

import Data.Successor as Successor
import Expect
import Fuzz exposing (Fuzzer)
import Test exposing (Test, describe, fuzz, fuzz2, test)


type alias Record =
    { date : Int, description : String, amount : Int, balance : Int }


find : { before : List Record, after : List Record } -> Record -> Maybe Record
find =
    Successor.find
        { identity = \record -> ( record.date, record.description, record.amount )
        , traits =
            \record ->
                [ String.fromInt record.date, record.description, String.fromInt record.amount ]
        }


{-| An open record keeps its place when other parts of the ledger change, is
recognised after an edit, and closes when it was deleted.
-}
suite : Test
suite =
    describe "finding a record after a reload"
        [ fuzz2 ledgerFuzzer (Fuzz.intRange 1 1000) "a record finds itself when balances move" <|
            \before shift ->
                let
                    after =
                        List.map (\record -> { record | balance = record.balance + shift }) before
                in
                List.map (find { before = before, after = after }) before
                    |> Expect.equal (List.map Just after)
        , fuzz openRecordFuzzer "an edited amount is followed" <|
            \( earlier, anyRecord, later ) ->
                let
                    open =
                        { anyRecord | description = "Rent" }

                    edited =
                        { open | amount = 7777 }
                in
                find { before = earlier ++ open :: later, after = earlier ++ edited :: later } open
                    |> Expect.equal (Just edited)
        , fuzz openRecordFuzzer "a deleted record never opens a different one" <|
            \( earlier, open, later ) ->
                find { before = earlier ++ open :: later, after = earlier ++ later } open
                    |> Maybe.map (\found -> { found | balance = open.balance })
                    |> Maybe.withDefault open
                    |> Expect.equal open
        , test "a change that could be either of two records closes the detail" <|
            \_ ->
                let
                    open =
                        Record 1 "Uber" 5 0
                in
                find
                    { before = [ open ]
                    , after = [ Record 1 "Uber" 80 0, Record 1 "Uber" 6 0 ]
                    }
                    open
                    |> Expect.equal Nothing
        , test "a new record sharing only the date is not a successor" <|
            \_ ->
                let
                    open =
                        Record 1 "Uber" 5 0
                in
                find { before = [ open ], after = [ Record 1 "Coffee" 9 0 ] } open
                    |> Expect.equal Nothing
        ]


{-| Few distinct values, so that records often look alike. Balances run on, as
they do in a register.
-}
ledgerFuzzer : Fuzzer (List Record)
ledgerFuzzer =
    Fuzz.map (List.indexedMap (\index record -> { record | balance = index }))
        (Fuzz.listOfLengthBetween 0 8 recordFuzzer)


openRecordFuzzer : Fuzzer ( List Record, Record, List Record )
openRecordFuzzer =
    Fuzz.map3
        (\earlier open later ->
            ( List.indexedMap (\index record -> { record | balance = index }) earlier
            , { open | balance = 100 }
            , List.indexedMap (\index record -> { record | balance = 101 + index }) later
            )
        )
        (Fuzz.listOfLengthBetween 0 4 recordFuzzer)
        recordFuzzer
        (Fuzz.listOfLengthBetween 0 4 recordFuzzer)


recordFuzzer : Fuzzer Record
recordFuzzer =
    Fuzz.map3 (\date description amount -> Record date description amount 0)
        (Fuzz.intRange 1 2)
        (Fuzz.oneOfValues [ "Coffee", "Uber" ])
        (Fuzz.intRange 1 3)
