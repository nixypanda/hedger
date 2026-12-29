module RegisterTest exposing (suite)

import Api.Register as Register
import Data.Completeness as Completeness
import Data.Date as Date
import Data.Decimal as Decimal
import Data.Freshness as Freshness
import Expect
import Fuzz
import Json.Decode as Decode
import Json.Encode as Encode
import Page.AccountRegister as Page
import Test exposing (Test, describe, fuzz, test)


{-| A register page may only be replaced or appended by the request that is
currently in flight. Completions for earlier requests are stale and must leave
the visible register untouched.
-}
suite : Test
suite =
    describe "Account register"
        [ test "decodes converted, partial, and multi-posting register data" <|
            \_ ->
                Decode.decodeString Register.decoder fixture
                    |> Result.map
                        (\response ->
                            { commodity = response.displayCommodity
                            , entryCount = List.length response.entries
                            , completeness =
                                response.entries
                                    |> List.drop 1
                                    |> List.head
                                    |> Maybe.map (.balance >> .completeness)
                            , nextCursor = response.nextCursor
                            }
                        )
                    |> Expect.equal
                        (Ok
                            { commodity = "INR"
                            , entryCount = 2
                            , completeness = Just Completeness.Partial
                            , nextCursor = Just "page-2"
                            }
                        )
        , fuzz accountFuzzer
            "only the active request can replace the register"
            activeRequestWins
        , test "a reload keeps an open entry that is older than the first page" <|
            \_ -> staysOpenAfterReload "2025-01-01" |> Expect.equal (Ok True)
        , test "a reload closes an open entry that the first page should hold" <|
            \_ -> staysOpenAfterReload "2025-03-01" |> Expect.equal (Ok False)
        , test "a reload does not swap an open older entry for a newer lookalike" <|
            \_ ->
                openAfterReload
                    { before = [ ( "2025-02-01", "200" ), ( "2025-01-01", "100" ) ]
                    , after = [ ( "2025-03-01", "300" ), ( "2025-02-01", "200" ) ]
                    , nextCursor = Just "page-2"
                    }
                    |> Expect.equal (Ok (Just ( "2025-01-01", "100" )))
        , test "a reload does not swap an open entry for the lookalike that pushed it off" <|
            \_ ->
                openAfterReload
                    { before = [ ( "2025-02-01", "100" ) ]
                    , after = [ ( "2025-03-01", "200" ) ]
                    , nextCursor = Just "page-2"
                    }
                    |> Expect.equal (Ok (Just ( "2025-02-01", "100" )))
        , test "an identical entry added later the same day does not take over the open one" <|
            \_ ->
                openAfterReload
                    { before = [ ( "2025-01-01", "100" ) ]
                    , after = [ ( "2025-01-01", "200" ), ( "2025-01-01", "100" ) ]
                    , nextCursor = Nothing
                    }
                    |> Expect.equal (Ok (Just ( "2025-01-01", "100" )))
        ]


{-| Opens the last `before` entry and reloads. Entries are dates and balances, and
otherwise identical. The answer is whichever of them is open afterwards.
-}
openAfterReload :
    { before : List ( String, String )
    , after : List ( String, String )
    , nextCursor : Maybe String
    }
    -> Result Decode.Error (Maybe ( String, String ))
openAfterReload { before, after, nextCursor } =
    let
        decodeEntries =
            List.map (\( date, balance ) -> rentOn date balance)
                >> List.foldr (Result.map2 (::)) (Ok [])

        reopened old new =
            case List.reverse old of
                [] ->
                    Nothing

                open :: _ ->
                    let
                        reloaded =
                            Page.init
                                |> loadFirstPage { sampleResponse | entries = old }
                                |> Page.selectDetail open
                                |> loadFirstPage
                                    { sampleResponse | entries = new, nextCursor = nextCursor }
                    in
                    List.map2 Tuple.pair (before ++ after) (old ++ new)
                        |> List.filter
                            (\( _, entry ) -> Page.selectDetail entry reloaded == reloaded)
                        |> List.head
                        |> Maybe.map Tuple.first
    in
    Result.map2 reopened (decodeEntries before) (decodeEntries after)


rentOn : String -> String -> Result Decode.Error Register.Entry
rentOn date balance =
    Result.map2
        (\entry quantity ->
            let
                previous =
                    entry.balance
            in
            { entry
                | balance =
                    { previous | raw = [ { commodity = "INR", quantity = quantity } ] }
            }
        )
        (entryOn date "Rent")
        (Decode.decodeString Decimal.decoder ("\"" ++ balance ++ "\""))


{-| The reloaded first page covers February only, and more pages follow it.
-}
staysOpenAfterReload : String -> Result Decode.Error Bool
staysOpenAfterReload openDate =
    Result.map2
        (\open page ->
            let
                reloaded =
                    Page.init
                        |> loadFirstPage { sampleResponse | entries = [ open ] }
                        |> Page.selectDetail open
                        |> loadFirstPage
                            { sampleResponse | entries = [ page ], nextCursor = Just "page-2" }
            in
            reloaded /= Page.clearDetail reloaded
        )
        (entryOn openDate "Opened")
        (entryOn "2025-02-01" "Listed")


loadFirstPage : Register.Response -> Page.Model -> Page.Model
loadFirstPage response model =
    let
        ( loading, request ) =
            Page.beginLoading "Assets:Cash" model
    in
    Page.receive request (Ok response) loading


entryOn : String -> String -> Result Decode.Error Register.Entry
entryOn date description =
    Decode.decodeString Register.decoder fixture
        |> Result.andThen
            (\response ->
                Decode.decodeString Date.decoder ("\"" ++ date ++ "\"")
                    |> Result.map2 (\entry day -> { entry | date = day, description = description })
                        (response.entries
                            |> List.head
                            |> Result.fromMaybe (Decode.Failure "no entries" Encode.null)
                        )
            )


accountFuzzer : Fuzz.Fuzzer (List String)
accountFuzzer =
    Fuzz.list
        (Fuzz.oneOfValues
            [ "Assets:Cash"
            , "Assets:Bank"
            , "Expenses:Travel"
            ]
        )


activeRequestWins : List String -> Expect.Expectation
activeRequestWins accounts =
    let
        trace =
            List.foldl issueAccount initialTrace ("Assets:Cash" :: accounts)

        issued =
            trace.issued

        lastIndex =
            List.length issued - 1

        emptyResponse =
            { sampleResponse | entries = [] }

        afterStale =
            List.range 0 (lastIndex - 1)
                |> List.foldl
                    (\index model -> applyResponse issued index sampleResponse model)
                    trace.model

        activeResponse =
            applyResponse issued lastIndex sampleResponse afterStale

        replacedResponse =
            applyResponse issued lastIndex emptyResponse afterStale
    in
    Expect.all
        [ \_ -> Expect.equal (Page.visibleResponse trace.model) (Page.visibleResponse afterStale)
        , \_ -> Expect.equal (Just sampleResponse) (Page.visibleResponse activeResponse)
        , \_ -> Expect.equal (Just emptyResponse) (Page.visibleResponse replacedResponse)
        ]
        ()


applyResponse : List Page.Request -> Int -> Register.Response -> Page.Model -> Page.Model
applyResponse issued index response model =
    Page.receive (requestAt index issued) (Ok response) model


type alias Trace =
    { model : Page.Model
    , issued : List Page.Request
    }


initialTrace : Trace
initialTrace =
    { model = Page.init, issued = [] }


issueAccount : String -> Trace -> Trace
issueAccount account trace =
    let
        ( nextModel, request ) =
            Page.beginLoading account trace.model
    in
    { model = nextModel, issued = trace.issued ++ [ request ] }


requestAt : Int -> List Page.Request -> Page.Request
requestAt index issued =
    issued
        |> List.drop index
        |> List.head
        |> Maybe.withDefault fallbackRequest


fallbackRequest : Page.Request
fallbackRequest =
    Page.beginLoading "Assets:Cash" Page.init |> Tuple.second


sampleResponse : Register.Response
sampleResponse =
    { metadata =
        { revision = Just "revision-a"
        , asOf = Nothing
        , freshness = Freshness.Fresh
        , warnings = []
        }
    , displayCommodity = "INR"
    , entries = []
    , nextCursor = Nothing
    }


fixture : String
fixture =
    """{
  "metadata": {
    "revision": "revision-a",
    "freshness": "fresh",
    "warnings": []
  },
  "displayCommodity": "INR",
  "entries": [
    {
      "date": "2025-01-01",
      "description": "Salary",
      "account": "Assets:Cash",
      "amount": {
        "raw": [ { "commodity": "INR", "quantity": "100" } ],
        "display": [ { "commodity": "INR", "quantity": "100" } ],
        "completeness": "complete"
      },
      "balance": {
        "raw": [ { "commodity": "INR", "quantity": "100" } ],
        "display": [ { "commodity": "INR", "quantity": "100" } ],
        "completeness": "complete"
      }
    },
    {
      "date": "2025-01-02",
      "description": "Converted USD purchase",
      "account": "Assets:Cash, Expenses:Travel",
      "amount": {
        "raw": [ { "commodity": "USD", "quantity": "-10" } ],
        "display": [ { "commodity": "INR", "quantity": "-830" } ],
        "completeness": "complete"
      },
      "balance": {
        "raw": [
          { "commodity": "INR", "quantity": "100" },
          { "commodity": "JPY", "quantity": "1000" }
        ],
        "display": [
          { "commodity": "INR", "quantity": "-730" },
          { "commodity": "JPY", "quantity": "1000" }
        ],
        "completeness": "partial"
      }
    }
  ],
  "nextCursor": "page-2"
}"""
