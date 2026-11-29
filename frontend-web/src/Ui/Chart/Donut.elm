module Ui.Chart.Donut exposing (view)

import Element exposing (Element)
import Html.Attributes as Attr
import Path
import Shape
import Svg
import Svg.Attributes as SvgA
import Svg.Events as SvgE
import Ui.Common as Common


view :
    { size : Int
    , outerRadius : Float
    , innerRadius : Float
    , padAngle : Float
    , cornerRadius : Float
    , selectedOffset : Float
    , label : String
    , items : List item
    , value : item -> Float
    , color : Int -> item -> Element.Color
    , itemLabel : item -> String
    , selected : Maybe Int
    , onSelect : Int -> msg
    , backgroundColor : Element.Color
    }
    -> Element msg
view config =
    let
        positiveItems =
            config.items
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, item ) -> config.value item > 0)

        values =
            List.map (Tuple.second >> config.value) positiveItems

        pieData =
            Shape.pie
                { outerRadius = config.outerRadius
                , innerRadius = config.innerRadius
                , padAngle = config.padAngle
                , cornerRadius = config.cornerRadius
                , startAngle = 0
                , endAngle = 2 * pi
                , padRadius = 0
                , valueFn = identity
                , sortingFn = \_ _ -> EQ
                }
                values

        renderSlice index item arc =
            let
                isSelected =
                    config.selected == Just index

                midAngle =
                    (arc.startAngle + arc.endAngle) / 2

                offset =
                    if isSelected then
                        config.selectedOffset

                    else
                        0

                classes =
                    if config.selected == Nothing || isSelected then
                        "ui-chart-motion"

                    else
                        "ui-chart-motion ui-donut-dimmed"
            in
            Svg.g
                [ SvgA.transform
                    ("translate "
                        ++ String.fromFloat (offset * cos midAngle)
                        ++ " "
                        ++ String.fromFloat (offset * sin midAngle)
                    )
                , SvgA.cursor "pointer"
                , SvgA.class classes
                , SvgE.onClick (config.onSelect index)
                , Attr.tabindex 0
                , Attr.attribute "role" "button"
                , Attr.attribute "aria-label" (config.itemLabel item)
                ]
                [ Path.element (Shape.arc arc)
                    [ SvgA.fill (Common.toCssColor (config.color index item))
                    , SvgA.stroke (Common.toCssColor config.backgroundColor)
                    , SvgA.strokeWidth
                        (if isSelected then
                            "3"

                         else
                            "1"
                        )
                    ]
                ]

        indexedSlices =
            List.map2 (\( index, item ) arc -> ( index, item, arc )) positiveItems pieData

        ( selectedSlices, unselectedSlices ) =
            List.partition
                (\( index, _, _ ) -> config.selected == Just index)
                indexedSlices

        center =
            toFloat config.size / 2
    in
    Element.el
        [ Element.width (Element.px config.size)
        , Element.height (Element.px config.size)
        ]
        (Element.html
            (Svg.svg
                [ SvgA.viewBox
                    ("0 0 " ++ String.fromInt config.size ++ " " ++ String.fromInt config.size)
                , SvgA.width (String.fromInt config.size)
                , SvgA.height (String.fromInt config.size)
                , SvgA.style "overflow: visible"
                , Attr.attribute "role" "img"
                , Attr.attribute "aria-label" config.label
                ]
                [ Svg.g
                    [ SvgA.transform
                        ("translate("
                            ++ String.fromFloat center
                            ++ ","
                            ++ String.fromFloat center
                            ++ ")"
                        )
                    ]
                    (List.map
                        (\( index, item, arc ) -> renderSlice index item arc)
                        (unselectedSlices ++ selectedSlices)
                    )
                ]
            )
        )
