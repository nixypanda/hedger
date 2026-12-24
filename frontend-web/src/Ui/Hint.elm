module Ui.Hint exposing (heading)

{-| A heading with a "?" that explains it. `main.css` shows the explanation while
the "?" is hovered or has keyboard focus; `open` keeps it shown after a tap, since
touch screens have no hover.
-}

import Element exposing (Element)
import Element.Background as Background
import Element.Border as Border
import Element.Events as Events
import Element.Font as Font
import Element.Input as Input
import Element.Region as Region
import Html.Attributes as Attr
import Ui.Common as Common
import Ui.DesignTokens as Tokens
import Ui.Icon as Icon
import Ui.Theme exposing (Theme)
import Ui.Typography as Typography


heading :
    Theme
    ->
        { id : String
        , title : String
        , explanation : String
        , open : Bool
        , onToggle : msg
        , onClose : msg
        }
    -> Element msg
heading theme config =
    Element.row
        [ Element.width Element.fill
        , Element.spacing Tokens.space8
        , Common.uiClass "ui-hint"
        , Element.above (explanationView theme config.id config.explanation config.open)
        ]
        [ Element.el
            (Typography.label
                ++ [ Typography.fontWeight Typography.SemiBold, Region.heading 3 ]
            )
            (Element.text config.title)
        , Input.button
            [ Common.uiClass "ui-hint-button"
            , Region.description ("Explain " ++ config.title)
            , attribute "aria-describedby" config.id
            , attribute "aria-expanded" (boolean config.open)
            , Events.onLoseFocus config.onClose
            ]
            { onPress = Just config.onToggle
            , label =
                Icon.view
                    { icon = Icon.Help
                    , size = Tokens.iconSizeSmall
                    , color = theme.textMuted
                    }
            }
        ]


explanationView : Theme -> String -> String -> Bool -> Element msg
explanationView theme id explanation open =
    Element.el
        [ Element.width Element.fill
        , Common.uiClass "ui-hint-explanation"
        , attribute "data-ui-hint-open" (boolean open)
        , attribute "role" "tooltip"
        , Element.htmlAttribute (Attr.id id)
        ]
        (Element.paragraph
            (Typography.caption
                ++ [ Element.padding Tokens.space12
                   , Element.spacing Tokens.space4
                   , Background.color theme.elevatedBg
                   , Font.color theme.textPrimary
                   , Border.rounded Tokens.radiusSmall
                   , Border.width Tokens.borderHairline
                   , Border.color theme.divider
                   , Common.uiClass "ui-card-shadow"
                   ]
            )
            [ Element.text explanation ]
        )


attribute : String -> String -> Element.Attribute msg
attribute name value =
    Element.htmlAttribute (Attr.attribute name value)


boolean : Bool -> String
boolean value =
    if value then
        "true"

    else
        "false"
