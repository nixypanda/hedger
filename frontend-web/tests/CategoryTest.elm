module CategoryTest exposing (suite)

import Data.Decimal as Decimal exposing (Decimal)
import Element
import Expect
import Html.Attributes as Attr
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Ui.Surface exposing (DonutLayout(..))
import Ui.Theme as Theme
import View.Analytics.Category as Category
import View.Analytics.Types exposing (Palette(..))


suite : Test
suite =
    describe "signed category balances"
        [ test "refunds remain negative in category rows" refundAmount
        , test "positive percentages use only the charted positive total" positiveShare
        , test "negative slices are explicitly explained" negativeNotice
        , test "refunds have no positive donut slice" noRefundSlice
        ]


refundAmount : () -> Expect.Expectation
refundAmount _ =
    categoryView
        |> Query.has [ Selector.text "-30.00" ]


positiveShare : () -> Expect.Expectation
positiveShare _ =
    categoryView
        |> Query.has [ Selector.text "100.00 (100%)" ]


negativeNotice : () -> Expect.Expectation
negativeNotice _ =
    categoryView
        |> Query.has
            [ Selector.text
                "Negative balances reduce the net total and are excluded from slices."
            ]


noRefundSlice : () -> Expect.Expectation
noRefundSlice _ =
    categoryView
        |> Query.hasNot [ Selector.attribute (Attr.attribute "aria-label" "refund slice") ]


categoryView : Query.Single ()
categoryView =
    Category.categoryCard Theme.light
        DonutStacked
        600
        { title = "Expenses"
        , commodity = ""
        , breakdown =
            { period = "2024-05"
            , total = decimal "70"
            , items =
                [ { account = "expenses:travel", accountType = Nothing, quantity = decimal "100" }
                , { account = "expenses:refund", accountType = Nothing, quantity = decimal "-30" }
                ]
            , otherItems = []
            }
        , palette = NegativePalette
        , otherExpanded = False
        , onOtherToggle = ()
        , highlightedCategory = Nothing
        , onSliceClick = always ()
        }
        |> Element.layout []
        |> Query.fromHtml


decimal : String -> Decimal
decimal =
    Decimal.fromString >> Result.withDefault Decimal.zero
