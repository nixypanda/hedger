module Page.Cashflow exposing (Model, Msg(..), init, initForLedger, update, view)

import Api.Client as Api
import Api.Error as ApiError exposing (ApiError)
import Component.Analysis as Analysis
import Data.Analytics as Analytics
import Data.Freshness exposing (Freshness(..))
import Data.Transaction exposing (Transaction)
import Element exposing (Element)
import Lib.RemoteData as RemoteData exposing (RemoteData(..))
import Ui.Button as Button
import Ui.DesignTokens as Tokens
import Ui.Env exposing (Env)
import Ui.Feedback as Feedback
import Ui.Icon as Icon
import Ui.Notice as Notice
import Ui.Page as Page
import Ui.Skeleton as Skeleton
import Ui.Theme exposing (Theme)
import Ui.Typography as Typography
import Ui.Viewport as Viewport exposing (Viewport)
import View.Analytics.Types as AnalyticsTypes
import View.QueryPanel as QueryPanel
import View.States as States
import View.Transaction as TransactionView



-- MODEL


type Model
    = Model ModelData


type alias ModelData =
    { ledgerId : String
    , response : RemoteData ApiError Analytics.CashflowResponse
    , draftQuery : String
    , appliedQuery : String
    , analysis : Analysis.Model
    }


init : ( Model, Cmd Msg )
init =
    initForLedger "default"


initForLedger : String -> ( Model, Cmd Msg )
initForLedger ledgerId =
    let
        ( analysis, effects ) =
            Analysis.requestReport (analysisContext "") Analysis.init

        data =
            { ledgerId = ledgerId
            , response = Loading Nothing
            , draftQuery = ""
            , appliedQuery = ""
            , analysis = analysis
            }
    in
    ( Model data, performEffects ledgerId effects )



-- UPDATE


type Msg
    = Refresh
    | DraftChanged String
    | ApplyQuery
    | ClearQuery
    | ResponseLoaded Int (Result ApiError Analytics.CashflowResponse)
    | AnalysisMsg Analysis.Msg


update : Msg -> Model -> ( Model, Cmd Msg )
update msg (Model data) =
    case msg of
        Refresh ->
            let
                ( analysis, effects ) =
                    Analysis.refresh
                        (analysisContext data.appliedQuery)
                        data.analysis
            in
            ( Model
                { data
                    | response = RemoteData.beginLoading data.response
                    , analysis = analysis
                }
            , performEffects data.ledgerId effects
            )

        DraftChanged draft ->
            ( Model { data | draftQuery = draft }, Cmd.none )

        ApplyQuery ->
            applyQuery (String.trim data.draftQuery) data

        ClearQuery ->
            applyQuery "" { data | draftQuery = "" }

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
                            (analysisContext data.appliedQuery)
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
                    Analysis.update (analysisContext data.appliedQuery) analysisMsg data.analysis

                response =
                    if List.any isReportEffect effects then
                        RemoteData.beginLoading data.response

                    else
                        data.response
            in
            ( Model { data | analysis = analysis, response = response }
            , performEffects data.ledgerId effects
            )


applyQuery : String -> ModelData -> ( Model, Cmd Msg )
applyQuery query data =
    let
        context =
            analysisContext query

        ( analysis, effects ) =
            Analysis.queryChanged context data.analysis
    in
    ( Model
        { data
            | appliedQuery = query
            , analysis = analysis
            , response = RemoteData.beginLoading data.response
        }
    , performEffects data.ledgerId effects
    )


analysisContext : String -> Analysis.Context
analysisContext query =
    { config = analysisConfig
    , query = query
    }


analysisConfig : Analysis.Config
analysisConfig =
    { timelineSectionTitle = "Cash flow over time"
    , timelineTitle = "Income and expenses"
    , netLabel = "Net"
    , showCalendarDisplayControl = True
    , positive =
        { label = "Income"
        , monthActivityTitle = "Income calendar"
        , yearActivityTitle = "Income activity"
        , activityKind = Analytics.IncomeActivity
        , palette = AnalyticsTypes.PositivePalette
        , tone = AnalyticsTypes.IncomeTone
        }
    , negative =
        { label = "Expenses"
        , monthActivityTitle = "Expenses calendar"
        , yearActivityTitle = "Expense activity"
        , activityKind = Analytics.ExpenseActivity
        , palette = AnalyticsTypes.NegativePalette
        , tone = AnalyticsTypes.ExpenseTone
        }
    }


analysisReport : Analytics.CashflowResponse -> Analysis.Report
analysisReport response =
    { displayCommodity = response.displayCommodity
    , asOf = response.metadata.asOf
    , timeline =
        if response.timelineAvailable then
            Analysis.TimelineAvailable response.timeline

        else
            Analysis.TimelineUnavailable
                ("There is no cashflow to show because none of the income or expenses "
                    ++ "can be converted to the display commodity."
                )
                response.timeline
    , positiveBreakdown = response.incomeBreakdown
    , negativeBreakdown = response.expenseBreakdown
    , warnings = response.warnings
    }


performEffects : String -> List Analysis.Effect -> Cmd Msg
performEffects ledgerId effects =
    effects |> List.map (performEffect ledgerId) |> Cmd.batch


performEffect : String -> Analysis.Effect -> Cmd Msg
performEffect ledgerId effect =
    case effect of
        Analysis.FetchReport token request ->
            Api.getCashflow ledgerId request (ResponseLoaded token)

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
        Just selectedTransaction ->
            transactionView viewport theme selectedTransaction

        Nothing ->
            dashboard env data


transactionView : Viewport -> Theme -> Transaction -> Element Msg
transactionView viewport theme selectedTransaction =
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
        , body = [ TransactionView.transactionDetail theme selectedTransaction ]
        }


dashboard : Env -> ModelData -> Element Msg
dashboard env data =
    let
        theme =
            env.theme

        viewport =
            env.viewport
    in
    Page.scaffold viewport
        theme
        { header =
            { leading = Nothing
            , title = Typography.pageTitle theme "Cashflow"
            , subtitle = Just "Income, expenses, categories, and daily activity"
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
        , body =
            queryPanel theme viewport data
                :: dashboardContent env data
        }


queryPanel : Theme -> Viewport -> ModelData -> Element Msg
queryPanel theme viewport data =
    QueryPanel.view
        { theme = theme
        , compact = Viewport.isCompact (Viewport.contentLayout viewport)
        , draftQuery = data.draftQuery
        , onDraftChanged = DraftChanged
        , onApply = ApplyQuery
        , onClear = ClearQuery
        , queryError = Maybe.map ApiError.message (queryError data.response)
        , helpText =
            "Filter this entire dashboard with an hledger query. Category, timeline, "
                ++ "and activity results always use the same applied filter."
        , examples =
            [ "acct:expenses"
            , "desc:grocery"
            , "date:2026-01-01..2026-07-31"
            , "cur:INR"
            , "status:*"
            ]
        , baseId = "cashflow-query"
        }


dashboardContent : Env -> ModelData -> List (Element Msg)
dashboardContent env data =
    let
        theme =
            env.theme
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
                    [ filteredCountSkeleton theme
                    , Analysis.skeleton env analysisConfig
                    ]

        Just response ->
            [ Typography.mutedBody theme
                (String.fromInt response.filteredCount
                    ++ " of "
                    ++ String.fromInt response.totalCount
                    ++ " transactions"
                )
            , Element.map AnalysisMsg
                (Analysis.view
                    env
                    analysisConfig
                    (analysisReport response)
                    data.analysis
                )
            ]
                ++ refreshFailureNotice theme data.response


queryError : RemoteData ApiError value -> Maybe ApiError
queryError remote =
    case remote of
        Failure error _ ->
            if ApiError.isQueryError error then
                Just error

            else
                Nothing

        _ ->
            Nothing


filteredCountSkeleton : Theme -> Element msg
filteredCountSkeleton theme =
    Skeleton.block theme Tokens.skeletonLineLong Tokens.bodyTextHeight


responseLoading : RemoteData error value -> Bool
responseLoading remote =
    case remote of
        Loading _ ->
            True

        _ ->
            False


responseFreshness : RemoteData ApiError Analytics.CashflowResponse -> Freshness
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


refreshFailureNotice : Theme -> RemoteData ApiError Analytics.CashflowResponse -> List (Element Msg)
refreshFailureNotice theme remote =
    case remote of
        Failure error (Just _) ->
            if ApiError.isQueryError error then
                []

            else
                [ Notice.view theme
                    { placement = Notice.Bottom
                    , tone = Notice.Danger
                    , icon = Icon.AlertTriangle
                    , message =
                        "Refresh failed; showing stale data: "
                            ++ ApiError.message error
                    , actions = []
                    , id = Just "cashflow-refresh-error"
                    }
                ]

        _ ->
            []
