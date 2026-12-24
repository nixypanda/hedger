module View.Analytics.Timeline exposing
    ( netWorthPerformanceChart
    , positiveNegativeTimelineChart
    )

import Data.Analytics exposing (PerformancePoint, TimelinePoint)
import Data.Date exposing (Date)
import Data.Decimal as Decimal
import Data.Formatting as Formatting
import Data.PeriodLabel as PeriodLabel
import Element exposing (Element)
import Element.Background as Background
import Element.Border as Border
import Element.Font as Font
import Ui.Chart.Cartesian as Cartesian
import Ui.DesignTokens as Tokens
import Ui.Theme exposing (Theme)
import Ui.Typography as Typography


positiveNegativeTimelineChart :
    Theme
    ->
        { commodity : String
        , asOf : Maybe Date
        , points : List TimelinePoint
        , selected : Maybe String
        , onSelect : String -> msg
        , availableWidth : Int
        , positiveLabel : String
        , negativeLabel : String
        , netLabel : String
        }
    -> Element msg
positiveNegativeTimelineChart theme config =
    let
        selectedPoint =
            config.selected
                |> Maybe.andThen
                    (\period -> List.filter (.period >> (==) period) config.points |> List.head)

        chart =
            Cartesian.view theme
                { availableWidth = config.availableWidth
                , height = Tokens.chartHeightTimeline
                , targetSlotWidth =
                    if List.any PeriodLabel.isYear config.points then
                        52

                    else
                        40
                , label = "Assets and liabilities timeline"
                , items = config.points
                , key = .period
                , xLabel = PeriodLabel.tick >> Just
                , describe =
                    \point ->
                        PeriodLabel.title config.asOf point
                            ++ ": "
                            ++ String.toLower config.positiveLabel
                            ++ " "
                            ++ Formatting.formatDecimalDisplay config.commodity point.positive
                            ++ ", "
                            ++ String.toLower config.negativeLabel
                            ++ " "
                            ++ Formatting.formatDecimalDisplay config.commodity point.negative
                            ++ (missingNote point
                                    |> Maybe.map (\note -> ". " ++ note)
                                    |> Maybe.withDefault ""
                               )
                , selected = config.selected
                , onSelect = config.onSelect
                , formatTick = Formatting.formatAxisValue config.commodity
                , domain = Cartesian.SymmetricAroundZero
                , series =
                    [ Cartesian.Bars
                        { value = .positive >> Decimal.toFloat
                        , baseline = always 0
                        , color = theme.positive
                        }
                    , Cartesian.Bars
                        { value = \point -> negativeBaseline point - Decimal.toFloat point.negative
                        , baseline = negativeBaseline
                        , color = theme.negative
                        }
                    , Cartesian.Line
                        { value = .net >> Decimal.toFloat >> Just
                        , color = theme.primary
                        , width = 2.6
                        , markers = Cartesian.SelectedMarkers
                        }
                    ]
                }
    in
    Element.column [ Element.width Element.fill, Element.spacing Tokens.space12 ]
        [ chart
        , selectedPoint
            |> Maybe.map
                (\point ->
                    selectedPeriodDetails theme
                        (PeriodLabel.title config.asOf point)
                        [ { label = config.positiveLabel
                          , value = Formatting.formatDecimalDisplay config.commodity point.positive
                          , color = theme.positive
                          }
                        , { label = config.negativeLabel
                          , value = Formatting.formatDecimalDisplay config.commodity point.negative
                          , color = theme.negative
                          }
                        , { label = config.netLabel
                          , value = Formatting.formatDecimalDisplay config.commodity point.net
                          , color = theme.primary
                          }
                        ]
                        (missingNote point)
                )
            |> Maybe.withDefault Element.none
        ]


{-| The negative series counts against the net, so an ordinary expense hangs
below zero. A refund or an overpaid liability is a negative one and rises above
zero; it then starts where the positive bar ends, or the two would overlap and
hide each other.
-}
negativeBaseline : TimelinePoint -> Float
negativeBaseline point =
    let
        positive =
            Decimal.toFloat point.positive
    in
    if positive * Decimal.toFloat point.negative < 0 then
        positive

    else
        0


netWorthPerformanceChart :
    Theme
    ->
        { commodity : String
        , asOf : Maybe Date
        , points : List PerformancePoint
        , selected : Maybe String
        , onSelect : String -> msg
        , availableWidth : Int
        }
    -> Element msg
netWorthPerformanceChart theme config =
    let
        selectedPoint =
            config.selected
                |> Maybe.andThen
                    (\period -> List.filter (.period >> (==) period) config.points |> List.head)

        chart =
            Cartesian.view theme
                { availableWidth = config.availableWidth
                , height = Tokens.chartHeightStandard
                , targetSlotWidth = 52
                , label = "Net investment and net worth timeline"
                , items = config.points
                , key = .period
                , xLabel = PeriodLabel.tick >> Just
                , describe =
                    \point ->
                        PeriodLabel.title config.asOf point
                            ++ ": net investment "
                            ++ Formatting.formatDecimalDisplay config.commodity point.netInvestment
                            ++ ", net worth "
                            ++ Formatting.formatDecimalDisplay config.commodity point.netWorth
                , selected = config.selected
                , onSelect = config.onSelect
                , formatTick = Formatting.formatAxisValue config.commodity
                , domain = Cartesian.PaddedExtent { ratio = 0.12, minimum = 1 }
                , series =
                    [ Cartesian.AreaBetween
                        { first = .netWorth >> Decimal.toFloat >> Just
                        , second = .netInvestment >> Decimal.toFloat >> Just
                        , positiveColor = theme.positive
                        , negativeColor = theme.negative
                        , opacity = 0.18
                        }
                    , Cartesian.Line
                        { value = .netWorth >> Decimal.toFloat >> Just
                        , color = theme.primary
                        , width = 2.6
                        , markers = Cartesian.SelectedMarkers
                        }
                    , Cartesian.Line
                        { value = .netInvestment >> Decimal.toFloat >> Just
                        , color = theme.positive
                        , width = 2.4
                        , markers = Cartesian.SelectedMarkers
                        }
                    ]
                }
    in
    Element.column [ Element.width Element.fill, Element.spacing Tokens.space12 ]
        [ chart
        , selectedPoint
            |> Maybe.map
                (\point ->
                    let
                        gainLoss =
                            Decimal.toFloat point.gainLoss

                        gainLossLabel =
                            if gainLoss >= 0 then
                                "Gain"

                            else
                                "Loss"

                        gainLossColor =
                            if gainLoss >= 0 then
                                theme.positive

                            else
                                theme.negative
                    in
                    selectedPeriodDetails theme
                        (PeriodLabel.title config.asOf point)
                        [ { label = "Net investment"
                          , value =
                                Formatting.formatDecimalDisplay
                                    config.commodity
                                    point.netInvestment
                          , color = theme.positive
                          }
                        , { label = "Net worth"
                          , value =
                                Formatting.formatDecimalDisplay
                                    config.commodity
                                    point.netWorth
                          , color = theme.primary
                          }
                        , { label = gainLossLabel
                          , value = Formatting.formatFloatDisplay config.commodity (abs gainLoss)
                          , color = gainLossColor
                          }
                        ]
                        Nothing
                )
            |> Maybe.withDefault Element.none
        ]


selectedPeriodDetails :
    Theme
    -> String
    -> List { label : String, value : String, color : Element.Color }
    -> Maybe String
    -> Element msg
selectedPeriodDetails theme period metrics note =
    Element.column
        [ Element.width Element.fill
        , Element.spacing Tokens.space8
        , Element.padding Tokens.space12
        , Background.color theme.primarySoft
        , Border.rounded Tokens.radiusControl
        ]
        [ Element.el
            (Typography.body ++ [ Typography.fontWeight Typography.SemiBold ])
            (Element.text period)
        , Element.wrappedRow
            [ Element.width Element.fill
            , Element.spacing Tokens.space16
            ]
            (List.map (selectedPeriodMetric theme) metrics)
        , note
            |> Maybe.map (Typography.mutedParagraph theme)
            |> Maybe.withDefault Element.none
        ]


missingNote : TimelinePoint -> Maybe String
missingNote point =
    if List.isEmpty point.missingCommodities then
        Nothing

    else
        Just
            ("Partial: excludes "
                ++ String.join ", " point.missingCommodities
                ++ ", which cannot be converted"
            )


selectedPeriodMetric :
    Theme
    -> { label : String, value : String, color : Element.Color }
    -> Element msg
selectedPeriodMetric theme metric =
    Element.column
        [ Element.spacing Tokens.space4
        , Element.width (Element.fillPortion Tokens.layoutPortionSingle)
        ]
        [ Typography.mutedCaption theme metric.label
        , Element.el
            (Typography.body
                ++ Typography.numeric
                ++ [ Typography.fontWeight Typography.SemiBold
                   , Font.color metric.color
                   ]
            )
            (Element.text metric.value)
        ]
