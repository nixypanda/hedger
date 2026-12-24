module Page.NetWorth exposing (Model, Msg(..), init, initForLedger, update, view)

import Api.Client as Api
import Api.Error as ApiError exposing (ApiError)
import Component.Analysis as Analysis
import Data.Analytics as Analytics
import Data.Freshness exposing (Freshness(..))
import Data.PeriodLabel as PeriodLabel
import Data.Transaction exposing (Transaction)
import Element exposing (Element)
import Lib.RemoteData as RemoteData exposing (RemoteData(..))
import Ui.Button as Button
import Ui.Chip as Chip
import Ui.DesignTokens as Tokens
import Ui.Env exposing (Env)
import Ui.Feedback as Feedback
import Ui.Icon as Icon
import Ui.Notice as Notice
import Ui.Page as Page
import Ui.Skeleton as Skeleton
import Ui.Surface as Surface
import Ui.Theme exposing (Theme)
import Ui.Typography as Typography
import Ui.Viewport as Viewport exposing (Viewport)
import View.Analytics.Kpi as Kpi
import View.Analytics.Legend as Legend
import View.Analytics.Timeline as Timeline
import View.Analytics.Types as AnalyticsTypes
import View.States as States
import View.Transaction as TransactionView



-- MODEL


type Model
    = Model ModelData


type alias ModelData =
    { ledgerId : String
    , response : RemoteData ApiError Analytics.NetWorthResponse
    , analysis : Analysis.Model
    , selectedPerformance : Maybe String
    }


init : ( Model, Cmd Msg )
init =
    initForLedger "default"


initForLedger : String -> ( Model, Cmd Msg )
initForLedger ledgerId =
    let
        ( analysis, effects ) =
            Analysis.requestReport analysisContext Analysis.init

        data =
            { ledgerId = ledgerId
            , response = Loading Nothing
            , analysis = analysis
            , selectedPerformance = Nothing
            }
    in
    ( Model data, performEffects ledgerId effects )



-- UPDATE


type Msg
    = Refresh
    | ResponseLoaded Int (Result ApiError Analytics.NetWorthResponse)
    | AnalysisMsg Analysis.Msg
    | PerformanceSelected String


update : Msg -> Model -> ( Model, Cmd Msg )
update msg (Model data) =
    case msg of
        Refresh ->
            let
                ( analysis, effects ) =
                    Analysis.refresh analysisContext data.analysis
            in
            ( Model
                { data
                    | response = RemoteData.beginLoading data.response
                    , analysis = analysis
                }
            , performEffects data.ledgerId effects
            )

        ResponseLoaded token result ->
            case result of
                Err error ->
                    case Analysis.reportFailed token data.analysis of
                        Nothing ->
                            ( Model data, Cmd.none )

                        Just analysis ->
                            ( Model
                                { data
                                    | response =
                                        Failure error (RemoteData.value data.response)
                                    , analysis = analysis
                                }
                            , Cmd.none
                            )

                Ok loadedResponse ->
                    case
                        Analysis.reportLoaded
                            token
                            analysisContext
                            (analysisReport loadedResponse)
                            data.analysis
                    of
                        Nothing ->
                            ( Model data, Cmd.none )

                        Just ( analysis, effects ) ->
                            ( Model
                                { data
                                    | response = Success loadedResponse
                                    , analysis = analysis
                                }
                            , performEffects data.ledgerId effects
                            )

        AnalysisMsg analysisMsg ->
            let
                ( analysis, effects ) =
                    Analysis.update analysisContext analysisMsg data.analysis

                response =
                    if List.any isReportEffect effects then
                        RemoteData.beginLoading data.response

                    else
                        data.response

                selectedPerformance =
                    case analysisMsg of
                        Analysis.GranularitySelected _ ->
                            Nothing

                        _ ->
                            data.selectedPerformance
            in
            ( Model
                { data
                    | analysis = analysis
                    , response = response
                    , selectedPerformance = selectedPerformance
                }
            , performEffects data.ledgerId effects
            )

        PerformanceSelected period ->
            ( Model
                { data
                    | selectedPerformance =
                        if data.selectedPerformance == Just period then
                            Nothing

                        else
                            Just period
                }
            , Cmd.none
            )


analysisContext : Analysis.Context
analysisContext =
    { config = analysisConfig
    , query = ""
    }


analysisConfig : Analysis.Config
analysisConfig =
    { timelineSectionTitle = "Balance over time"
    , timelineTitle = "Assets and liabilities"
    , netLabel = "Net worth"
    , showCalendarDisplayControl = False
    , positive =
        { label = "Assets"
        , monthActivityTitle = "Asset activity"
        , yearActivityTitle = "Asset activity"
        , activityKind = Analytics.AssetActivity
        , palette = AnalyticsTypes.AssetPalette
        , tone = AnalyticsTypes.AssetTone
        }
    , negative =
        { label = "Liabilities"
        , monthActivityTitle = "Liability activity"
        , yearActivityTitle = "Liability activity"
        , activityKind = Analytics.LiabilityActivity
        , palette = AnalyticsTypes.LiabilityPalette
        , tone = AnalyticsTypes.LiabilityTone
        }
    }


analysisReport : Analytics.NetWorthResponse -> Analysis.Report
analysisReport response =
    { displayCommodity = response.displayCommodity
    , asOf = response.metadata.asOf
    , timeline = Analysis.TimelineAvailable response.timeline
    , positiveBreakdown = response.assetsBreakdown
    , negativeBreakdown = response.liabilitiesBreakdown
    , warnings = response.warnings
    }


performEffects : String -> List Analysis.Effect -> Cmd Msg
performEffects ledgerId effects =
    effects |> List.map (performEffect ledgerId) |> Cmd.batch


performEffect : String -> Analysis.Effect -> Cmd Msg
performEffect ledgerId effect =
    case effect of
        Analysis.FetchReport token request ->
            Api.getNetWorth ledgerId request (ResponseLoaded token)

        Analysis.FetchActivity side token request ->
            Api.getActivity ledgerId request (Analysis.ActivityLoaded side token >> AnalysisMsg)


isReportEffect : Analysis.Effect -> Bool
isReportEffect effect =
    case effect of
        Analysis.FetchReport _ _ ->
            True

        Analysis.FetchActivity _ _ _ ->
            False



-- VIEW


view : Env -> Model -> Element Msg
view env (Model data) =
    let
        theme =
            env.theme

        viewport =
            env.viewport
    in
    case Analysis.transaction data.analysis of
        Just transaction ->
            transactionView viewport theme transaction

        Nothing ->
            dashboard env data


{-| The cards follow the selected period, so they say so when it is not the latest.
-}
cardTitle : Analytics.NetWorthResponse -> String -> String
cardTitle response title =
    let
        selected =
            response.assetsBreakdown.period

        latest =
            response.timeline |> List.reverse |> List.head |> Maybe.map .period
    in
    case response.timeline |> List.filter (.period >> (==) selected) |> List.head of
        Just point ->
            if latest == Just selected then
                title

            else
                title ++ " · " ++ PeriodLabel.title response.metadata.asOf point

        Nothing ->
            title


transactionView : Viewport -> Theme -> Transaction -> Element Msg
transactionView viewport theme transaction =
    Page.scaffold viewport
        theme
        { header =
            { leading =
                Just
                    (Button.iconButtonWithTone theme
                        { icon = Icon.ChevronLeft
                        , title = "Back"
                        , onPress = Just (AnalysisMsg Analysis.Back)
                        , tone = Button.Ghost
                        }
                    )
            , title = Typography.pageTitle theme "Transaction Detail"
            , subtitle = Nothing
            , actions = []
            }
        , body = [ TransactionView.transactionDetail theme transaction ]
        }


dashboard : Env -> ModelData -> Element Msg
dashboard env data =
    let
        theme =
            env.theme
    in
    Page.scaffold env.viewport
        theme
        { header =
            { leading = Nothing
            , title = Typography.pageTitle theme "Net Worth"
            , subtitle = Just "Assets, liabilities, performance, and activity"
            , actions =
                [ Element.map AnalysisMsg (Analysis.controlsView theme data.analysis)
                , States.refreshStatus theme
                    { freshness = responseFreshness data.response
                    , loading = responseLoading data.response
                    }
                , Button.refreshButton theme
                    { loading = responseLoading data.response
                    , onPress = Refresh
                    }
                ]
            }
        , body = dashboardContent env data
        }


dashboardContent : Env -> ModelData -> List (Element Msg)
dashboardContent env data =
    let
        theme =
            env.theme

        viewport =
            env.viewport

        layout =
            Viewport.contentLayout viewport

        chartWidth =
            let
                maxContainerWidth =
                    1280 - 2 * Viewport.contentPadding - 40
            in
            min maxContainerWidth (max 320 (Viewport.usableContentWidth viewport - 40))
    in
    case RemoteData.value data.response of
        Nothing ->
            case data.response of
                Failure error _ ->
                    [ Feedback.errorBanner theme (ApiError.message error)
                    , Button.textButton theme
                        { tone = Button.GhostFilled
                        , width = Button.ContentWidth
                        , label = "Retry"
                        , onPress = Refresh
                        , submitState = Nothing
                        , submittingLabel = Nothing
                        , trailing = Nothing
                        }
                    ]

                _ ->
                    [ netWorthSkeleton env ]

        Just response ->
            let
                titled =
                    cardTitle response
            in
            [ responsiveGrid layout
                [ Kpi.kpiCard theme
                    { title = titled "Net worth"
                    , commodity = response.displayCommodity
                    , kpi = response.netWorth
                    , color = theme.primary
                    , icon = Icon.TrendingUp
                    , decreaseIsPositive = False
                    }
                , Kpi.kpiCard theme
                    { title = titled "Assets"
                    , commodity = response.displayCommodity
                    , kpi = response.assets
                    , color = theme.asset
                    , icon = Icon.Wallet
                    , decreaseIsPositive = False
                    }
                , Kpi.kpiCard theme
                    { title = titled "Liabilities"
                    , commodity = response.displayCommodity
                    , kpi = response.liabilities
                    , color = theme.liability
                    , icon = Icon.Receipt
                    , decreaseIsPositive = True
                    }
                ]
            , Element.column [ Element.width Element.fill, Element.spacing Tokens.space12 ]
                [ Typography.sectionTitle theme "Performance"
                , Surface.card theme
                    [ Element.wrappedRow
                        [ Element.width Element.fill
                        , Element.spacing Tokens.space8
                        ]
                        [ Typography.cardTitle theme "Net Investment vs Net Worth"
                        , if response.incompletePeriods > 0 then
                            Chip.statusBadge theme
                                Chip.StatusWarning
                                (String.fromInt response.incompletePeriods ++ " incomplete")

                          else
                            Element.none
                        ]
                    , Timeline.netWorthPerformanceChart theme
                        { commodity = response.displayCommodity
                        , asOf = response.metadata.asOf
                        , points = response.performance
                        , selected = data.selectedPerformance
                        , onSelect = PerformanceSelected
                        , availableWidth = chartWidth
                        }
                    , Legend.chartLegend theme
                        [ ( theme.positive, "Net investment" )
                        , ( theme.primary, "Net worth" )
                        , ( theme.positive, "Gain" )
                        , ( theme.negative, "Loss" )
                        ]
                    ]
                ]
            , Element.map AnalysisMsg
                (Analysis.view
                    env
                    analysisConfig
                    (analysisReport response)
                    data.analysis
                )
            ]
                ++ refreshFailureNotice theme data.response


responsiveGrid : Viewport.ContentLayout -> List (Element msg) -> Element msg
responsiveGrid layout items =
    if Viewport.isCompact layout then
        Element.column [ Element.width Element.fill, Element.spacing Tokens.space16 ] items

    else
        Element.row [ Element.width Element.fill, Element.spacing Tokens.space16 ] items


netWorthSkeleton : Env -> Element Msg
netWorthSkeleton env =
    let
        theme =
            env.theme

        layout =
            Viewport.contentLayout env.viewport
    in
    Element.column [ Element.width Element.fill, Element.spacing Tokens.space24 ]
        [ responsiveGrid layout
            [ Skeleton.kpiCard theme
            , Skeleton.kpiCard theme
            , Skeleton.kpiCard theme
            ]
        , Element.column [ Element.width Element.fill, Element.spacing Tokens.space12 ]
            [ Typography.sectionTitle theme "Performance"
            , Skeleton.titledChartCard theme
                { chartHeight = Tokens.chartHeightStandard
                , title = "Net Investment vs Net Worth"
                , showLegend = True
                }
            ]
        , Analysis.skeleton env analysisConfig
        ]


responseLoading : RemoteData error value -> Bool
responseLoading remote =
    case remote of
        Loading _ ->
            True

        _ ->
            False


responseFreshness : RemoteData ApiError Analytics.NetWorthResponse -> Freshness
responseFreshness remote =
    case ( remote, RemoteData.value remote ) of
        ( Failure _ (Just _), _ ) ->
            Stale

        ( Failure _ Nothing, _ ) ->
            Unavailable

        ( _, Just response ) ->
            response.metadata.freshness

        ( _, Nothing ) ->
            Unavailable


refreshFailureNotice : Theme -> RemoteData ApiError Analytics.NetWorthResponse -> List (Element Msg)
refreshFailureNotice theme remote =
    case remote of
        Failure error (Just _) ->
            [ Notice.view theme
                { placement = Notice.Bottom
                , tone = Notice.Danger
                , icon = Icon.AlertTriangle
                , message =
                    "Refresh failed; showing stale data: "
                        ++ ApiError.message error
                , actions = []
                , id = Just "net-worth-refresh-error"
                }
            ]

        _ ->
            []
