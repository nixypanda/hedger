module Component.Analysis exposing
    ( Config
    , Context
    , Effect(..)
    , Model
    , Msg(..)
    , Report
    , Side(..)
    , SideConfig
    , Timeline(..)
    , activityResponse
    , calendarDisplay
    , controlsView
    , init
    , queryChanged
    , refresh
    , reportFailed
    , reportLoaded
    , reportRequest
    , requestReport
    , skeleton
    , transaction
    , update
    , view
    )

import Api.Analytics as AnalyticsApi
import Api.Error exposing (ApiError)
import Data.Analytics as Analytics
    exposing
        ( ActivityRange(..)
        , CategoryBreakdown
        , TimelinePoint
        )
import Data.Calendar as Calendar
import Data.Granularity exposing (Granularity(..))
import Data.Time as Time exposing (Depth(..), FiscalYearStartMonth(..), Month(..), Period(..))
import Data.Transaction as Transaction exposing (Transaction)
import Element exposing (Element)
import Html.Attributes as Attr
import Ui.Chip as Chip
import Ui.Common as Common
import Ui.DesignTokens as Tokens
import Ui.Env exposing (Env)
import Ui.Feedback as Feedback
import Ui.Input
import Ui.Page as Page
import Ui.Skeleton as Skeleton
import Ui.Surface as Surface exposing (DonutLayout(..))
import Ui.Theme exposing (Theme)
import Ui.Typography as Typography
import Ui.Viewport as Viewport exposing (Viewport)
import View.Analytics.Activity as Activity
import View.Analytics.Category as Category
import View.Analytics.Legend as Legend
import View.Analytics.Timeline as Timeline
import View.Analytics.Types as AnalyticsTypes exposing (LegendState(..))



-- MODEL


type Model
    = Model ModelData


type alias ModelData =
    { granularity : Granularity
    , depth : Depth
    , calendarDisplay : AnalyticsTypes.CalendarDisplay
    , period : Maybe Period
    , previousPeriodNudge : Int
    , nextPeriodNudge : Int
    , calendarMonth : Maybe Month
    , latestActivityMonth : Maybe Month
    , timeline : List TimelinePoint
    , positive : SideState
    , negative : SideState
    , mode : Mode
    , fiscalYearStartMonth : FiscalYearStartMonth
    , nextRequestToken : Int
    , activeReportToken : Maybe Int
    }


type alias SideState =
    { activity : ActivityState
    , otherExpanded : Bool
    , legendState : LegendState
    , selectedYearBucket : Maybe Analytics.ActivityBucket
    , donutHighlight : Maybe Int
    , calendarHighlight : Maybe Int
    }


type ActivityState
    = ActivityNotRequested
    | ActivityLoading (Maybe Int) (Maybe Analytics.ActivityResponse)
    | ActivityReady Analytics.ActivityResponse
    | ActivityFailed ApiError (Maybe Analytics.ActivityResponse)


type Mode
    = Exploring (Maybe Selection)
    | ViewingTransaction Selection Transaction


type Timeline
    = TimelineAvailable (List TimelinePoint)
    | TimelineUnavailable String (List TimelinePoint)


type alias Report =
    { displayCommodity : String
    , timeline : Timeline
    , positiveBreakdown : CategoryBreakdown
    , negativeBreakdown : CategoryBreakdown
    , warnings : List String
    }


type Selection
    = Selection Side Analytics.ActivityBucket


type Side
    = Positive
    | Negative


type alias Context =
    { config : Config
    , query : String
    }


type alias Config =
    { timelineSectionTitle : String
    , timelineTitle : String
    , netLabel : String
    , showCalendarDisplayControl : Bool
    , positive : SideConfig
    , negative : SideConfig
    }


type alias SideConfig =
    { label : String
    , monthActivityTitle : String
    , yearActivityTitle : String
    , activityKind : Analytics.ActivityKind
    , palette : AnalyticsTypes.Palette
    , tone : AnalyticsTypes.ActivityTone
    }


init : Model
init =
    Model
        { granularity = Monthly
        , depth = Depth 2
        , calendarDisplay = AnalyticsTypes.ByCategory
        , period = Nothing
        , previousPeriodNudge = 0
        , nextPeriodNudge = 0
        , calendarMonth = Nothing
        , latestActivityMonth = Nothing
        , timeline = []
        , positive = initialSide
        , negative = initialSide
        , mode = Exploring Nothing
        , fiscalYearStartMonth = FiscalYearStartMonth 4
        , nextRequestToken = 0
        , activeReportToken = Nothing
        }


initialSide : SideState
initialSide =
    { activity = ActivityNotRequested
    , otherExpanded = False
    , legendState = LegendCollapsed
    , selectedYearBucket = Nothing
    , donutHighlight = Nothing
    , calendarHighlight = Nothing
    }



-- UPDATE


type Msg
    = GranularitySelected Granularity
    | TimelineSelected String
    | PeriodChanged Int
    | PreviousPeriodBlocked
    | NextPeriodBlocked
    | DepthSelected Int
    | CalendarDisplaySelected AnalyticsTypes.CalendarDisplay
    | OtherToggled Side
    | LegendToggled Side
    | LegendCategoryHighlighted Side Int
    | DonutSliceClicked Side Int
    | ActivityLoaded Side Int (Result ApiError Analytics.ActivityResponse)
    | BucketSelected Side Analytics.ActivityBucket
    | YearBucketSelected Side Analytics.ActivityBucket
    | TransactionSelected Side Analytics.ActivityBucket Transaction
    | Back


type Effect
    = FetchReport Int AnalyticsApi.AnalyticsRequest
    | FetchActivity Side Int AnalyticsApi.ActivityRequest


update : Context -> Msg -> Model -> ( Model, List Effect )
update context msg (Model data) =
    case msg of
        GranularitySelected granularity ->
            let
                next =
                    { data
                        | granularity = granularity
                        , period = Nothing
                        , previousPeriodNudge = 0
                        , nextPeriodNudge = 0
                        , calendarMonth = Nothing
                        , positive = beginSideLoading data.positive
                        , negative = beginSideLoading data.negative
                        , mode = Exploring Nothing
                    }
            in
            withReportAndActivities context next

        TimelineSelected period ->
            case ( periodFromString data.granularity period, pointFor data.timeline period ) of
                ( Just selectedPeriod, Just point ) ->
                    let
                        selectedMonth =
                            calendarMonthForPeriod
                                data.fiscalYearStartMonth
                                data.granularity
                                selectedPeriod
                                point
                                |> Just

                        next =
                            selectPeriod selectedPeriod selectedMonth data
                    in
                    withReportAndActivities context next

                _ ->
                    ( Model data, [] )

        PeriodChanged offset ->
            case data.period of
                Just currentPeriod ->
                    let
                        adjacentPoint =
                            timelinePointAtOffset
                                data.granularity
                                offset
                                currentPeriod
                                data.timeline
                    in
                    case adjacentPoint of
                        Just point ->
                            case periodFromString data.granularity point.period of
                                Just period ->
                                    selectPeriod
                                        period
                                        (Just
                                            (calendarMonthForPeriod
                                                data.fiscalYearStartMonth
                                                data.granularity
                                                period
                                                point
                                            )
                                        )
                                        data
                                        |> withReportAndActivities context

                                Nothing ->
                                    ( Model data, [] )

                        Nothing ->
                            ( Model data, [] )

                _ ->
                    ( Model data, [] )

        PreviousPeriodBlocked ->
            if canStepPeriod -1 data then
                ( Model data, [] )

            else
                ( Model { data | previousPeriodNudge = data.previousPeriodNudge + 1 }, [] )

        NextPeriodBlocked ->
            if canStepPeriod 1 data then
                ( Model data, [] )

            else
                ( Model { data | nextPeriodNudge = data.nextPeriodNudge + 1 }, [] )

        DepthSelected requestedDepth ->
            case Time.depthFromInt requestedDepth of
                Nothing ->
                    ( Model data, [] )

                Just depth ->
                    withReportAndActivities context { data | depth = depth }

        CalendarDisplaySelected display ->
            ( Model
                { data
                    | calendarDisplay = display
                    , positive = clearCalendarHighlight data.positive
                    , negative = clearCalendarHighlight data.negative
                }
            , []
            )

        OtherToggled side ->
            let
                sideState =
                    sideFor side data

                next =
                    setSide side { sideState | otherExpanded = not sideState.otherExpanded } data
            in
            ( Model next, [] )

        LegendToggled side ->
            let
                sideState =
                    sideFor side data

                nextLegendState =
                    case sideState.legendState of
                        LegendCollapsed ->
                            LegendExpanded

                        LegendExpanded ->
                            LegendCollapsed

                next =
                    setSide side { sideState | legendState = nextLegendState } data
            in
            ( Model next, [] )

        LegendCategoryHighlighted side index ->
            let
                sideState =
                    sideFor side data

                nextIndex =
                    if sideState.calendarHighlight == Just index then
                        Nothing

                    else
                        Just index
            in
            ( Model (setSide side { sideState | calendarHighlight = nextIndex } data), [] )

        DonutSliceClicked side index ->
            let
                sideState =
                    sideFor side data

                nextIndex =
                    if sideState.donutHighlight == Just index then
                        Nothing

                    else
                        Just index
            in
            ( Model (setSide side { sideState | donutHighlight = nextIndex } data), [] )

        ActivityLoaded side token result ->
            let
                sideState =
                    sideFor side data
            in
            case sideState.activity of
                ActivityLoading (Just activeToken) stale ->
                    if token /= activeToken then
                        ( Model data, [] )

                    else
                        let
                            remote =
                                case result of
                                    Ok response ->
                                        ActivityReady response

                                    Err error ->
                                        ActivityFailed error stale

                            fiscalYearStartMonth =
                                result
                                    |> Result.toMaybe
                                    |> Maybe.andThen
                                        (Time.fiscalYearStartMonthFromInt
                                            << .fiscalYearStartMonth
                                        )
                                    |> Maybe.withDefault data.fiscalYearStartMonth
                        in
                        ( Model
                            (setSide side
                                { sideState | activity = remote }
                                { data | fiscalYearStartMonth = fiscalYearStartMonth }
                                |> refreshSelection side sideState.activity remote
                            )
                        , []
                        )

                _ ->
                    ( Model data, [] )

        BucketSelected side bucket ->
            let
                selection =
                    selectionFor data.mode

                nextSelection =
                    case selection of
                        Just (Selection selectedSide selectedBucket) ->
                            if selectedSide == side && selectedBucket.key == bucket.key then
                                Nothing

                            else
                                Just (Selection side bucket)

                        Nothing ->
                            Just (Selection side bucket)
            in
            ( Model { data | mode = Exploring nextSelection }, [] )

        YearBucketSelected side bucket ->
            let
                sideState =
                    sideFor side data

                nextBucket =
                    case sideState.selectedYearBucket of
                        Just selected ->
                            if selected.key == bucket.key then
                                Nothing

                            else
                                Just bucket

                        Nothing ->
                            Just bucket
            in
            ( Model (setSide side { sideState | selectedYearBucket = nextBucket } data), [] )

        TransactionSelected side bucket selectedTransaction ->
            ( Model
                { data
                    | mode = ViewingTransaction (Selection side bucket) selectedTransaction
                }
            , []
            )

        Back ->
            ( Model { data | mode = Exploring (selectionFor data.mode) }, [] )


queryChanged : Context -> Model -> ( Model, List Effect )
queryChanged context (Model data) =
    let
        next =
            { data
                | period = Nothing
                , previousPeriodNudge = 0
                , nextPeriodNudge = 0
                , calendarMonth = Nothing
                , positive = beginSideLoading data.positive
                , negative = beginSideLoading data.negative
                , mode = Exploring Nothing
            }
    in
    withReport context next


reportLoaded : Int -> Context -> Report -> Model -> Maybe ( Model, List Effect )
reportLoaded token context report (Model data) =
    if data.activeReportToken /= Just token then
        Nothing

    else
        let
            points =
                timelinePoints report.timeline

            -- The report may have been asked for the latest period, so only the
            -- report knows which one it describes.
            reportedPeriod =
                periodFromString data.granularity report.positiveBreakdown.period
                    |> orElse data.period

            period =
                syncedPeriod reportedPeriod points data.granularity

            pointMonth =
                Maybe.map2
                    (calendarMonthForPeriod data.fiscalYearStartMonth data.granularity)
                    period
                    (period |> Maybe.andThen (Time.periodToString >> pointFor points))

            requestedMonth =
                if period == data.period then
                    data.calendarMonth

                else
                    Nothing

            calendarMonth =
                requestedMonth |> orElse pointMonth

            latestActivityMonth =
                if data.granularity == Monthly then
                    case List.reverse points |> List.head of
                        Just point ->
                            Just (Time.monthFromDate point.startDate)

                        Nothing ->
                            data.latestActivityMonth

                else
                    data.latestActivityMonth

            next =
                { data
                    | timeline = points
                    , period = period
                    , previousPeriodNudge = 0
                    , nextPeriodNudge = 0
                    , calendarMonth = calendarMonth
                    , latestActivityMonth = latestActivityMonth
                    , activeReportToken = Nothing
                }
        in
        if calendarMonth == Nothing then
            Just ( Model (withoutActivities next), [] )

        else
            Just (withActivities context next)


{-| Without a period there is no activity to ask for, so nothing would ever
replace the activities that are still loading or shown from before.
-}
withoutActivities : ModelData -> ModelData
withoutActivities data =
    let
        cleared sideState =
            { sideState | activity = ActivityNotRequested, selectedYearBucket = Nothing }
    in
    { data
        | positive = cleared data.positive
        , negative = cleared data.negative
        , mode = Exploring Nothing
    }


reportFailed : Int -> Model -> Maybe Model
reportFailed token (Model data) =
    if data.activeReportToken == Just token then
        Just (Model { data | activeReportToken = Nothing })

    else
        Nothing


reportRequest : String -> Model -> AnalyticsApi.AnalyticsRequest
reportRequest query (Model data) =
    let
        period =
            if followsLatest data then
                Nothing

            else
                Maybe.map Time.periodToString data.period
    in
    { query = query
    , granularity = data.granularity
    , displayCommodity = Nothing
    , positivePeriod = period
    , negativePeriod = period
    , positiveDepth = Time.depthValue data.depth
    , negativeDepth = Time.depthValue data.depth
    }


{-| Whoever looks at the latest period wants whatever is latest after a reload.
An open transaction stays put, because moving on would take it off the screen.
-}
followsLatest : ModelData -> Bool
followsLatest data =
    case data.mode of
        Exploring _ ->
            data.period == latestPeriod data.granularity data.timeline

        ViewingTransaction _ _ ->
            False


withReport : Context -> ModelData -> ( Model, List Effect )
withReport context data =
    let
        token =
            data.nextRequestToken + 1

        next =
            { data | nextRequestToken = token, activeReportToken = Just token }
    in
    ( Model next, [ FetchReport token (reportRequest context.query (Model next)) ] )


requestReport : Context -> Model -> ( Model, List Effect )
requestReport context (Model data) =
    withReport context data


{-| Ask for everything on screen again without changing what is selected. A live
reload drops the responses still on their way, so activities that were loading
are requested here as well: waiting for the report would leave them loading
forever if it failed.
-}
refresh : Context -> Model -> ( Model, List Effect )
refresh context (Model data) =
    if List.any (.activity >> activityLoading) [ data.positive, data.negative ] then
        withReportAndActivities context data

    else
        withReport context data


withReportAndActivities : Context -> ModelData -> ( Model, List Effect )
withReportAndActivities context data =
    let
        ( Model reportData, reportEffects ) =
            withReport context data

        ( Model next, activityCommands ) =
            withActivities context reportData
    in
    ( Model next, reportEffects ++ activityCommands )


withActivities : Context -> ModelData -> ( Model, List Effect )
withActivities context data =
    List.foldl (beginActivityRequest context) ( Model data, [] ) [ Positive, Negative ]


beginActivityRequest : Context -> Side -> ( Model, List Effect ) -> ( Model, List Effect )
beginActivityRequest context side ( Model data, effects ) =
    case activityRequest context side data of
        Nothing ->
            ( Model data, effects )

        Just request ->
            let
                token =
                    data.nextRequestToken + 1

                sideState =
                    sideFor side data

                next =
                    setSide side
                        { sideState
                            | activity =
                                ActivityLoading (Just token) (activityValue sideState.activity)
                        }
                        { data | nextRequestToken = token }
            in
            ( Model next, effects ++ [ FetchActivity side token request ] )


activityRequest : Context -> Side -> ModelData -> Maybe AnalyticsApi.ActivityRequest
activityRequest context side data =
    data.calendarMonth
        |> Maybe.map
            (\month ->
                { kind = (sideConfigFor side context.config).activityKind
                , range = activityRange data.granularity
                , period =
                    if activityRange data.granularity == MonthActivity then
                        Time.monthToString month

                    else
                        Calendar.fiscalPeriodForMonth
                            (Time.fiscalYearStartMonthValue data.fiscalYearStartMonth)
                            (Time.monthToString month)
                , query = context.query
                , displayCommodity = Nothing
                , depth = Time.depthValue data.depth
                }
            )


controlsView : Theme -> Model -> Element Msg
controlsView theme (Model data) =
    Ui.Input.segmentedControl theme
        { label = "Granularity"
        , selected = data.granularity
        , options =
            { first = { label = "M", value = Monthly }
            , rest = [ { label = "Y", value = Yearly } ]
            }
        , onSelect = GranularitySelected
        }



-- VIEW


view : Env -> Config -> Report -> Model -> Element Msg
view env config report (Model data) =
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

        activityColumns =
            Viewport.activityCalendarColumns viewport

        sections =
            [ Element.column [ Element.width Element.fill, Element.spacing Tokens.space12 ]
                [ Typography.sectionTitle theme config.timelineSectionTitle
                , timelineView theme chartWidth config report data
                ]
            , Element.column [ Element.width Element.fill, Element.spacing Tokens.space12 ]
                [ compositionHeader theme layout report.warnings data
                , breakdownsView theme viewport config report data
                ]
            , activityViews theme viewport activityColumns config report data
            ]

        warningSections =
            if List.isEmpty report.warnings then
                []

            else
                [ Feedback.warningList theme report.warnings ]
    in
    Element.column [ Element.width Element.fill, Element.spacing Tokens.space16 ]
        (sections ++ warningSections)


skeleton : Env -> Config -> Element msg
skeleton env config =
    let
        theme =
            env.theme

        viewport =
            env.viewport

        layout =
            Viewport.contentLayout viewport

        donutLayout =
            donutLayoutFor viewport

        cardHeight =
            categoryCardHeight donutLayout 6

        maxLegendItems =
            legendCapacity viewport
    in
    Element.column [ Element.width Element.fill, Element.spacing Tokens.space16 ]
        [ Element.column [ Element.width Element.fill, Element.spacing Tokens.space12 ]
            [ Typography.sectionTitle theme config.timelineSectionTitle
            , Skeleton.timelineCard theme config.timelineTitle
            ]
        , Element.column [ Element.width Element.fill, Element.spacing Tokens.space12 ]
            [ compositionHeaderSkeleton theme layout
            , responsiveGrid viewport
                [ Skeleton.categoryCard
                    theme
                    donutLayout
                    cardHeight
                    config.positive.label
                , Skeleton.categoryCard
                    theme
                    donutLayout
                    cardHeight
                    config.negative.label
                ]
            ]
        , Element.column [ Element.width Element.fill, Element.spacing Tokens.space12 ]
            [ if config.showCalendarDisplayControl then
                calendarDisplayControlSkeleton theme

              else
                Element.none
            , responsiveGrid viewport
                [ Skeleton.activityCard theme maxLegendItems config.positive.monthActivityTitle
                , Skeleton.activityCard theme maxLegendItems config.negative.monthActivityTitle
                ]
            ]
        ]


compositionHeaderSkeleton : Theme -> Viewport.ContentLayout -> Element msg
compositionHeaderSkeleton theme layout =
    let
        container =
            if Viewport.isCompact layout then
                Element.wrappedRow

            else
                Element.row

        controlHeight =
            Tokens.minimumTouchTarget
                + 2
                * Tokens.space4
                + 2
                * Tokens.borderHairline
    in
    container [ Element.width Element.fill, Element.spacing Tokens.space12, Element.alignTop ]
        [ Element.row [ Element.width Element.fill, Element.spacing Tokens.space8 ]
            [ Element.el [ Element.width Element.fill ]
                (Typography.sectionTitle theme "Composition and activity")
            , compositionWarningSlot theme []
            ]
        , Element.column [ Element.width Element.fill, Element.spacing Tokens.space8 ]
            [ Element.row [ Element.width Element.fill, Element.spacing Tokens.space8 ]
                [ Element.el
                    [ Element.width (Element.fillPortion Tokens.layoutPortionSingle)
                    , Element.alignLeft
                    ]
                    (Typography.mutedBody theme "Period")
                , Element.row [ Element.width (Element.fillPortion Tokens.layoutPortionDouble) ]
                    [ Element.el [ Element.width Element.fill ] Element.none
                    , Skeleton.block theme Tokens.skeletonLineLong Tokens.minimumTouchTarget
                    ]
                ]
            , Element.row [ Element.width Element.fill, Element.spacing Tokens.space12 ]
                [ Element.el
                    [ Element.width (Element.fillPortion Tokens.layoutPortionSingle)
                    , Element.alignLeft
                    ]
                    (Typography.mutedBody theme "Account depth")
                , Element.row [ Element.width (Element.fillPortion Tokens.layoutPortionDouble) ]
                    [ Element.el [ Element.width Element.fill ] Element.none
                    , Skeleton.block theme Tokens.skeletonLineLong controlHeight
                    ]
                ]
            ]
        ]


calendarDisplayControlSkeleton : Theme -> Element msg
calendarDisplayControlSkeleton theme =
    let
        controlHeight =
            Tokens.minimumTouchTarget
                + 2
                * Tokens.space4
                + 2
                * Tokens.borderHairline
    in
    Element.wrappedRow [ Element.width Element.fill, Element.spacing Tokens.space12 ]
        [ Typography.mutedBody theme "Show calendar by"
        , Skeleton.block theme Tokens.skeletonLineLong controlHeight
        ]


compositionHeader : Theme -> Viewport.ContentLayout -> List String -> ModelData -> Element Msg
compositionHeader theme layout warnings data =
    let
        container =
            if Viewport.isCompact layout then
                Element.wrappedRow

            else
                Element.row
    in
    container [ Element.width Element.fill, Element.spacing Tokens.space12, Element.alignTop ]
        [ Element.row [ Element.width Element.fill, Element.spacing Tokens.space8 ]
            [ Element.el [ Element.width Element.fill ]
                (Typography.sectionTitle theme "Composition and activity")
            , compositionWarningSlot theme warnings
            ]
        , Element.column [ Element.width Element.fill, Element.spacing Tokens.space8 ]
            [ Element.row [ Element.width Element.fill, Element.spacing Tokens.space8 ]
                [ Element.el
                    [ Element.width (Element.fillPortion Tokens.layoutPortionSingle)
                    , Element.alignLeft
                    ]
                    (Typography.mutedBody theme "Period")
                , Element.row [ Element.width (Element.fillPortion Tokens.layoutPortionDouble) ]
                    [ Element.el [ Element.width Element.fill ] Element.none
                    , Page.periodNavigation theme
                        { label = selectedPeriodLabel data
                        , labelKind =
                            case data.granularity of
                                Monthly ->
                                    Page.MonthPeriodLabel

                                Yearly ->
                                    Page.FiscalYearPeriodLabel
                        , previous =
                            if canStepPeriod -1 data then
                                Page.PeriodAvailable (PeriodChanged -1)

                            else
                                Page.PeriodUnavailable
                                    { reason =
                                        if data.period == Nothing then
                                            "No period selected yet"

                                        else
                                            "No earlier period"
                                    , nudge = periodNudge data.previousPeriodNudge data
                                    , onPress = PreviousPeriodBlocked
                                    }
                        , next =
                            if canStepPeriod 1 data then
                                Page.PeriodAvailable (PeriodChanged 1)

                            else
                                Page.PeriodUnavailable
                                    { reason =
                                        if data.period == Nothing then
                                            "No period selected yet"

                                        else
                                            "No later period"
                                    , nudge = periodNudge data.nextPeriodNudge data
                                    , onPress = NextPeriodBlocked
                                    }
                        }
                    ]
                ]
            , Element.row [ Element.width Element.fill, Element.spacing Tokens.space12 ]
                [ Element.el
                    [ Element.width (Element.fillPortion Tokens.layoutPortionSingle)
                    , Element.alignLeft
                    ]
                    (Typography.mutedBody theme "Account depth")
                , Element.row [ Element.width (Element.fillPortion Tokens.layoutPortionDouble) ]
                    [ Element.el [ Element.width Element.fill ] Element.none
                    , Category.depthControl theme (Time.depthValue data.depth) DepthSelected
                    ]
                ]
            ]
        ]


selectedPeriodLabel : ModelData -> String
selectedPeriodLabel data =
    case data.granularity of
        Monthly ->
            data.period
                |> Maybe.map (Time.periodToString >> Calendar.periodLabel Monthly)
                |> Maybe.withDefault (missingPeriodLabel data)

        Yearly ->
            data.calendarMonth
                |> Maybe.map
                    (Time.monthToString
                        >> Calendar.fiscalPeriodForMonth
                            (Time.fiscalYearStartMonthValue data.fiscalYearStartMonth)
                        >> Calendar.fiscalPeriodLabel
                    )
                |> Maybe.withDefault (missingPeriodLabel data)


missingPeriodLabel : ModelData -> String
missingPeriodLabel data =
    if data.activeReportToken /= Nothing then
        "Loading…"

    else if List.isEmpty data.timeline then
        "No data"

    else
        "Unavailable"


periodNudge : Int -> ModelData -> Maybe Int
periodNudge counter data =
    if data.period == Nothing || counter == 0 then
        Nothing

    else
        Just counter


timelineView : Theme -> Int -> Config -> Report -> ModelData -> Element Msg
timelineView theme chartWidth config report data =
    case report.timeline of
        TimelineAvailable points ->
            Surface.cardWith
                [ Element.height
                    (Element.minimum
                        Tokens.analysisTimelineCardHeight
                        Element.shrink
                    )
                ]
                theme
                [ Typography.cardTitle theme config.timelineTitle
                , Timeline.positiveNegativeTimelineChart theme
                    { commodity = report.displayCommodity
                    , points = points
                    , selected = Maybe.map Time.periodToString data.period
                    , onSelect = TimelineSelected
                    , availableWidth = chartWidth
                    , positiveLabel = config.positive.label
                    , negativeLabel = config.negative.label
                    , netLabel = config.netLabel
                    }
                , Legend.chartLegend theme
                    [ ( theme.positive, config.positive.label )
                    , ( theme.negative, config.negative.label )
                    , ( theme.primary, config.netLabel )
                    ]
                ]

        TimelineUnavailable message _ ->
            Surface.cardWith
                [ Element.height (Element.px Tokens.analysisTimelineCardHeight) ]
                theme
                [ Typography.cardTitle theme config.timelineTitle
                , Element.el
                    [ Element.width Element.fill
                    , Element.height Element.fill
                    , Element.scrollbarY
                    , Common.minHeightZero
                    ]
                    (Feedback.errorBanner theme message)
                ]


breakdownsView : Theme -> Viewport -> Config -> Report -> ModelData -> Element Msg
breakdownsView theme viewport config report data =
    let
        donutLayout =
            donutLayoutFor viewport

        cardHeightFor breakdown sideState =
            categoryCardHeight
                donutLayout
                (categoryRowCount breakdown sideState)
    in
    responsiveGrid viewport
        [ categoryView
            theme
            donutLayout
            (cardHeightFor report.positiveBreakdown data.positive)
            config.positive
            Positive
            report.displayCommodity
            report.positiveBreakdown
            data.positive
        , categoryView
            theme
            donutLayout
            (cardHeightFor report.negativeBreakdown data.negative)
            config.negative
            Negative
            report.displayCommodity
            report.negativeBreakdown
            data.negative
        ]


donutLayoutFor : Viewport -> DonutLayout
donutLayoutFor viewport =
    case Viewport.contentLayout viewport of
        Viewport.Wide ->
            DonutBeside

        _ ->
            DonutStacked


categoryCardHeight : DonutLayout -> Int -> Int
categoryCardHeight donutLayout rowCount =
    case donutLayout of
        DonutStacked ->
            min
                Tokens.analysisCategoryCardCompactHeight
                (stackedCategoryCardHeight rowCount)

        DonutBeside ->
            Tokens.analysisCategoryCardHeight


stackedCategoryCardHeight : Int -> Int
stackedCategoryCardHeight rowCount =
    let
        rows =
            max 1 rowCount

        rowsHeight =
            rows
                * Tokens.analysisCategoryRowHeight
                + (rows - 1)
                * Tokens.space12
    in
    2
        * Tokens.space20
        + 2
        * Tokens.borderHairline
        + Tokens.chartTitleHeight
        + Tokens.space12
        + Tokens.analyticsDonutSize
        + Tokens.space16
        + rowsHeight


categoryRowCount : CategoryBreakdown -> SideState -> Int
categoryRowCount breakdown sideState =
    List.length breakdown.items
        + (if sideState.otherExpanded then
            List.length breakdown.otherItems

           else
            0
          )


categoryView :
    Theme
    -> DonutLayout
    -> Int
    -> SideConfig
    -> Side
    -> String
    -> CategoryBreakdown
    -> SideState
    -> Element Msg
categoryView theme donutLayout cardHeight config side commodity breakdown sideState =
    Category.categoryCard theme
        donutLayout
        cardHeight
        { title = config.label
        , commodity = commodity
        , breakdown = breakdown
        , palette = config.palette
        , otherExpanded = sideState.otherExpanded
        , onOtherToggle = OtherToggled side
        , highlightedCategory = sideState.donutHighlight
        , onSliceClick = DonutSliceClicked side
        }


activityViews :
    Theme
    -> Viewport
    -> Int
    -> Config
    -> Report
    -> ModelData
    -> Element Msg
activityViews theme viewport columns config report data =
    let
        maxLegendItems =
            legendCapacity viewport
    in
    Element.column [ Element.width Element.fill, Element.spacing Tokens.space12 ]
        [ if config.showCalendarDisplayControl then
            calendarDisplayControl theme data.calendarDisplay

          else
            Element.none
        , responsiveGrid viewport
            [ activityView
                theme
                columns
                maxLegendItems
                data.granularity
                config.positive
                Positive
                report.displayCommodity
                data
            , activityView
                theme
                columns
                maxLegendItems
                data.granularity
                config.negative
                Negative
                report.displayCommodity
                data
            ]
        ]


compositionWarningSlot : Theme -> List String -> Element msg
compositionWarningSlot theme warnings =
    if List.isEmpty warnings then
        Element.el
            [ Element.width (Element.px Tokens.skeletonLineShort)
            , Element.height (Element.px Tokens.chartTitleHeight)
            ]
            Element.none

    else
        let
            count =
                List.length warnings

            description =
                String.join " · " warnings

            label =
                String.fromInt count
                    ++ (if count == 1 then
                            " warning"

                        else
                            " warnings"
                       )
        in
        Element.el
            [ Element.width (Element.px Tokens.skeletonLineShort)
            , Element.height (Element.px Tokens.chartTitleHeight)
            , Element.alignRight
            , Element.htmlAttribute (Attr.title description)
            , Element.htmlAttribute (Attr.attribute "aria-label" description)
            ]
            (Element.el [ Element.centerY ]
                (Chip.statusBadge theme Chip.StatusWarning label)
            )


calendarDisplayControl : Theme -> AnalyticsTypes.CalendarDisplay -> Element Msg
calendarDisplayControl theme selected =
    Element.wrappedRow [ Element.width Element.fill, Element.spacing Tokens.space12 ]
        [ Typography.mutedBody theme "Show calendar by"
        , Ui.Input.segmentedControl theme
            { label = "Calendar display"
            , selected = selected
            , options =
                { first = { label = "Category", value = AnalyticsTypes.ByCategory }
                , rest = [ { label = "Movement", value = AnalyticsTypes.ByMovement } ]
                }
            , onSelect = CalendarDisplaySelected
            }
        ]


legendCapacity : Viewport -> Int
legendCapacity viewport =
    if Viewport.usesTwoColumnCards viewport then
        3

    else
        4


yearLoadingMonths : ModelData -> Int
yearLoadingMonths data =
    case latestYearActivityMonth data of
        Just (Month latest) ->
            let
                startMonth =
                    Time.fiscalYearStartMonthValue data.fiscalYearStartMonth

                monthsSinceStart =
                    if latest.month >= startMonth then
                        latest.month - startMonth + 1

                    else
                        latest.month + 13 - startMonth
            in
            clamp 1 12 monthsSinceStart

        Nothing ->
            12


latestYearActivityMonth : ModelData -> Maybe Month
latestYearActivityMonth data =
    case data.latestActivityMonth of
        Just month ->
            Just month

        Nothing ->
            List.reverse data.timeline
                |> List.head
                |> Maybe.map (.startDate >> Time.monthFromDate)


activityView :
    Theme
    -> Int
    -> Int
    -> Granularity
    -> SideConfig
    -> Side
    -> String
    -> ModelData
    -> Element Msg
activityView theme columns maxLegendItems granularity config side commodity data =
    case ( data.calendarMonth, (sideFor side data).activity ) of
        ( Just month, _ ) ->
            activityViewFor theme
                columns
                maxLegendItems
                granularity
                config
                side
                commodity
                data
                month

        ( Nothing, ActivityNotRequested ) ->
            Activity.noActivity theme (activityTitle granularity config)

        ( Nothing, _ ) ->
            Skeleton.activityCard theme maxLegendItems (activityTitle granularity config)


activityTitle : Granularity -> SideConfig -> String
activityTitle granularity config =
    case granularity of
        Monthly ->
            config.monthActivityTitle

        Yearly ->
            config.yearActivityTitle


activityViewFor :
    Theme
    -> Int
    -> Int
    -> Granularity
    -> SideConfig
    -> Side
    -> String
    -> ModelData
    -> Month
    -> Element Msg
activityViewFor theme columns maxLegendItems granularity config side commodity data calendarMonth =
    let
        sideState =
            sideFor side data

        month =
            Time.monthToString calendarMonth

        fiscalYear =
            Calendar.fiscalPeriodForMonth
                (Time.fiscalYearStartMonthValue data.fiscalYearStartMonth)
                month

        showsFiscalYear response =
            response.range == YearActivity && response.period == fiscalYear

        loadingAnotherYear =
            activityLoading sideState.activity
                && not
                    (activityValue sideState.activity
                        |> Maybe.map showsFiscalYear
                        |> Maybe.withDefault False
                    )
    in
    case granularity of
        Monthly ->
            Activity.activityMonth theme
                { title = config.monthActivityTitle
                , period = month
                , commodity = commodity
                , tone = config.tone
                , calendarDisplay = data.calendarDisplay
                , response = activityValue sideState.activity
                , selectedBucket = selectedBucketFor side data.mode
                , onSelect = BucketSelected side
                , onTransaction = TransactionSelected side
                , legendState = sideState.legendState
                , onLegendToggle = LegendToggled side
                , highlightedCategory = sideState.calendarHighlight
                , onCategoryHighlight = LegendCategoryHighlighted side
                , maxVisible = maxLegendItems
                }

        Yearly ->
            Activity.activityYear theme
                { title = config.yearActivityTitle
                , commodity = commodity
                , tone = config.tone
                , calendarDisplay = data.calendarDisplay
                , response = activityValue sideState.activity
                , selectedBucket = sideState.selectedYearBucket
                , onSelect = YearBucketSelected side
                , onTransaction = TransactionSelected side
                , columns = columns
                , loading = loadingAnotherYear
                , loadingMonths = yearLoadingMonths data
                , legendState = sideState.legendState
                , onLegendToggle = LegendToggled side
                , highlightedCategory = sideState.calendarHighlight
                , onCategoryHighlight = LegendCategoryHighlighted side
                , maxVisible = maxLegendItems
                }


transaction : Model -> Maybe Transaction
transaction (Model data) =
    case data.mode of
        Exploring _ ->
            Nothing

        ViewingTransaction _ selectedTransaction ->
            Just selectedTransaction


activityResponse : Side -> Model -> Maybe Analytics.ActivityResponse
activityResponse side (Model data) =
    activityValue (sideFor side data).activity


calendarDisplay : Model -> AnalyticsTypes.CalendarDisplay
calendarDisplay (Model data) =
    data.calendarDisplay


beginSideLoading : SideState -> SideState
beginSideLoading sideState =
    { sideState
        | activity = beginActivityLoading sideState.activity
        , selectedYearBucket = Nothing
        , legendState = LegendCollapsed
        , donutHighlight = Nothing
        , calendarHighlight = Nothing
    }


clearCalendarHighlight : SideState -> SideState
clearCalendarHighlight sideState =
    { sideState | calendarHighlight = Nothing, legendState = LegendCollapsed }


selectPeriod : Period -> Maybe Month -> ModelData -> ModelData
selectPeriod period calendarMonth data =
    { data
        | period = Just period
        , previousPeriodNudge = 0
        , nextPeriodNudge = 0
        , calendarMonth = calendarMonth
        , positive = beginSideLoading data.positive
        , negative = beginSideLoading data.negative
        , mode = Exploring Nothing
    }


activityRange : Granularity -> ActivityRange
activityRange granularity =
    case granularity of
        Monthly ->
            MonthActivity

        Yearly ->
            YearActivity


sideFor : Side -> ModelData -> SideState
sideFor side data =
    case side of
        Positive ->
            data.positive

        Negative ->
            data.negative


setSide : Side -> SideState -> ModelData -> ModelData
setSide side sideState data =
    case side of
        Positive ->
            { data | positive = sideState }

        Negative ->
            { data | negative = sideState }


sideConfigFor : Side -> Config -> SideConfig
sideConfigFor side config =
    case side of
        Positive ->
            config.positive

        Negative ->
            config.negative


selectionFor : Mode -> Maybe Selection
selectionFor mode =
    case mode of
        Exploring selection ->
            selection

        ViewingTransaction selection _ ->
            Just selection


{-| Selections hold a whole bucket, so a reloaded ledger would otherwise keep
showing the old transactions of the selected day or month. A response for
another period says nothing about an open transaction.
-}
refreshSelection : Side -> ActivityState -> ActivityState -> ModelData -> ModelData
refreshSelection side before after data =
    let
        buckets =
            activityBuckets after

        current bucket =
            case List.filter (.key >> (==) bucket.key) buckets of
                found :: _ ->
                    Just found

                [] ->
                    if List.isEmpty bucket.transactions then
                        Just bucket

                    else
                        Nothing

        samePeriod =
            Maybe.map .period (activityValue before) == Maybe.map .period (activityValue after)

        currentTransaction =
            Transaction.successor
                { before = List.concatMap .transactions (activityBuckets before)
                , after = List.concatMap .transactions buckets
                }

        sideState =
            sideFor side data

        mode =
            case data.mode of
                Exploring (Just (Selection selectedSide bucket)) ->
                    if selectedSide == side then
                        Exploring (current bucket |> Maybe.map (Selection side))

                    else
                        data.mode

                ViewingTransaction (Selection selectedSide bucket) selectedTransaction ->
                    if selectedSide == side && samePeriod then
                        case currentTransaction selectedTransaction of
                            Just found ->
                                ViewingTransaction
                                    (Selection side (current bucket |> Maybe.withDefault bucket))
                                    found

                            Nothing ->
                                Exploring (current bucket |> Maybe.map (Selection side))

                    else
                        data.mode

                Exploring Nothing ->
                    data.mode
    in
    setSide side
        { sideState
            | selectedYearBucket = sideState.selectedYearBucket |> Maybe.andThen current
        }
        { data | mode = mode }


selectedBucketFor : Side -> Mode -> Maybe Analytics.ActivityBucket
selectedBucketFor side mode =
    case selectionFor mode of
        Just (Selection selectedSide bucket) ->
            if selectedSide == side then
                Just bucket

            else
                Nothing

        Nothing ->
            Nothing


activityValue : ActivityState -> Maybe Analytics.ActivityResponse
activityValue activity =
    case activity of
        ActivityNotRequested ->
            Nothing

        ActivityLoading _ stale ->
            stale

        ActivityReady response ->
            Just response

        ActivityFailed _ stale ->
            stale


activityBuckets : ActivityState -> List Analytics.ActivityBucket
activityBuckets =
    activityValue >> Maybe.map .buckets >> Maybe.withDefault []


activityLoading : ActivityState -> Bool
activityLoading activity =
    case activity of
        ActivityLoading _ _ ->
            True

        _ ->
            False


beginActivityLoading : ActivityState -> ActivityState
beginActivityLoading activity =
    ActivityLoading Nothing (activityValue activity)


timelinePoints : Timeline -> List TimelinePoint
timelinePoints timeline =
    case timeline of
        TimelineAvailable points ->
            points

        TimelineUnavailable _ points ->
            points


orElse : Maybe value -> Maybe value -> Maybe value
orElse fallback maybeValue =
    case maybeValue of
        Just _ ->
            maybeValue

        Nothing ->
            fallback


syncedPeriod : Maybe Period -> List { point | period : String } -> Granularity -> Maybe Period
syncedPeriod requested points granularity =
    case requested of
        Just period ->
            if List.any (periodMatches granularity period) points then
                Just period

            else
                latestPeriod granularity points

        Nothing ->
            latestPeriod granularity points


latestPeriod : Granularity -> List { point | period : String } -> Maybe Period
latestPeriod granularity points =
    List.reverse points
        |> List.filterMap (.period >> periodFromString granularity)
        |> List.head


periodMatches : Granularity -> Period -> { point | period : String } -> Bool
periodMatches granularity period point =
    periodFromString granularity point.period == Just period


canStepPeriod : Int -> ModelData -> Bool
canStepPeriod offset data =
    case data.period of
        Nothing ->
            False

        Just period ->
            case timelinePointAtOffset data.granularity offset period data.timeline of
                Just _ ->
                    True

                Nothing ->
                    False


timelinePointAtOffset :
    Granularity
    -> Int
    -> Period
    -> List TimelinePoint
    -> Maybe TimelinePoint
timelinePointAtOffset granularity offset currentPeriod points =
    points
        |> List.indexedMap Tuple.pair
        |> List.filter (Tuple.second >> periodMatches granularity currentPeriod)
        |> List.head
        |> Maybe.andThen
            (\( currentIndex, _ ) ->
                let
                    targetIndex =
                        currentIndex + offset
                in
                if targetIndex < 0 then
                    Nothing

                else
                    points
                        |> List.drop targetIndex
                        |> List.head
            )


calendarMonthForPeriod :
    FiscalYearStartMonth
    -> Granularity
    -> Period
    -> TimelinePoint
    -> Month
calendarMonthForPeriod fiscalYearStartMonth granularity period point =
    case ( granularity, period ) of
        ( Yearly, YearPeriod year ) ->
            Month
                { year = year
                , month = Time.fiscalYearStartMonthValue fiscalYearStartMonth
                }

        _ ->
            Time.monthFromDate point.startDate


pointFor : List TimelinePoint -> String -> Maybe TimelinePoint
pointFor points period =
    List.filter (.period >> (==) period) points |> List.head


periodFromString : Granularity -> String -> Maybe Period
periodFromString granularity value =
    case granularity of
        Monthly ->
            Time.monthFromString value |> Maybe.map MonthPeriod

        Yearly ->
            if String.length value == 4 && String.all Char.isDigit value then
                String.toInt value |> Maybe.map YearPeriod

            else
                Nothing


responsiveGrid : Viewport -> List (Element msg) -> Element msg
responsiveGrid viewport items =
    if Viewport.usesTwoColumnCards viewport then
        Element.row [ Element.width Element.fill, Element.spacing Tokens.space16 ] items

    else
        Element.column [ Element.width Element.fill, Element.spacing Tokens.space16 ] items
