module Page exposing (Context, Model(..), Msg(..), OutMsg(..), init, refresh, update, view)

import Api.Ledgers as Ledgers
import Element exposing (Element)
import Page.Account as AccountPage
import Page.AccountRegister as AccountRegisterPage
import Page.Cashflow as CashflowPage
import Page.Investments as InvestmentsPage
import Page.NetWorth as NetWorthPage
import Page.Settings as SettingsPage
import Page.Transactions as TransactionsPage
import Route exposing (Route(..))
import Ui.Env exposing (Env)
import Ui.Theme exposing (Mode)



-- MODEL


type Model
    = AccountsPage AccountPage.Model
    | TransactionsPage TransactionsPage.Model
    | AccountRegisterPage AccountRegisterPage.Model
    | NetWorthPage NetWorthPage.Model
    | CashflowPage CashflowPage.Model
    | InvestmentsPage InvestmentsPage.Model
    | SettingsPage SettingsPage.Model


type alias Context =
    { route : Route
    , env : Env
    , ledgerId : String
    , ledgers : List Ledgers.Ledger
    }


mapAccountOutMsg : AccountPage.OutMsg -> OutMsg
mapAccountOutMsg outMsg =
    case outMsg of
        AccountPage.NoOutMsg ->
            NoOutMsg

        AccountPage.Navigate route ->
            Navigate route


init : Context -> Maybe Model -> ( Model, Cmd Msg, OutMsg )
init context maybeExistingModel =
    case ( context.route, maybeExistingModel ) of
        ( Transactions, Just (TransactionsPage existingModel) ) ->
            let
                ( nextModel, request ) =
                    TransactionsPage.beginLoading existingModel
            in
            ( TransactionsPage nextModel
            , Cmd.map GotTransactionsMsg (TransactionsPage.fetchForLedger context.ledgerId request)
            , NoOutMsg
            )

        ( NetWorth, _ ) ->
            let
                ( model, command ) =
                    NetWorthPage.initForLedger context.ledgerId
            in
            ( NetWorthPage model, Cmd.map GotNetWorthMsg command, NoOutMsg )

        ( Cashflow, _ ) ->
            let
                ( model, command ) =
                    CashflowPage.initForLedger context.ledgerId
            in
            ( CashflowPage model, Cmd.map GotCashflowMsg command, NoOutMsg )

        ( Investments, _ ) ->
            let
                ( model, command ) =
                    InvestmentsPage.initForLedger context.ledgerId
            in
            ( InvestmentsPage model, Cmd.map GotInvestmentsMsg command, NoOutMsg )

        ( Transactions, _ ) ->
            let
                ( nextModel, request ) =
                    TransactionsPage.beginLoading (TransactionsPage.initForLedger context.ledgerId)
            in
            ( TransactionsPage nextModel
            , Cmd.map GotTransactionsMsg (TransactionsPage.fetchForLedger context.ledgerId request)
            , NoOutMsg
            )

        ( Accounts, Just (AccountsPage existingModel) ) ->
            ( AccountsPage (AccountPage.beginLoading existingModel)
            , Cmd.map GotAccountsMsg (AccountPage.fetchForLedger context.ledgerId)
            , NoOutMsg
            )

        ( Accounts, _ ) ->
            ( AccountsPage (AccountPage.beginLoading AccountPage.init)
            , Cmd.map GotAccountsMsg (AccountPage.fetchForLedger context.ledgerId)
            , NoOutMsg
            )

        ( Account accountName, Just (AccountRegisterPage existingModel) ) ->
            let
                ( nextModel, request ) =
                    AccountRegisterPage.beginLoading accountName existingModel
            in
            ( AccountRegisterPage nextModel
            , Cmd.map GotAccountRegisterMsg <|
                AccountRegisterPage.fetchForLedger context.ledgerId request
            , NoOutMsg
            )

        ( Account accountName, _ ) ->
            let
                ( nextModel, request ) =
                    AccountRegisterPage.beginLoading
                        accountName
                        (AccountRegisterPage.initForLedger context.ledgerId)
            in
            ( AccountRegisterPage nextModel
            , Cmd.map GotAccountRegisterMsg <|
                AccountRegisterPage.fetchForLedger context.ledgerId request
            , NoOutMsg
            )

        ( AccountValue _, Just (AccountsPage existingModel) ) ->
            ( AccountsPage (AccountPage.beginLoading existingModel)
            , Cmd.map GotAccountsMsg (AccountPage.fetchForLedger context.ledgerId)
            , NoOutMsg
            )

        ( AccountValue accountName, _ ) ->
            ( AccountsPage
                (AccountPage.beginLoading
                    (AccountPage.initWithValueSelected accountName)
                )
            , Cmd.map GotAccountsMsg (AccountPage.fetchForLedger context.ledgerId)
            , NoOutMsg
            )

        ( Settings, _ ) ->
            ( SettingsPage (SettingsPage.init context.env.theme.mode)
            , Cmd.none
            , NoOutMsg
            )



-- UPDATE


{-| Reload what the current page shows after its journal changed. Unlike
navigating, this keeps the filters, the selections, and the content on screen.
-}
refresh : Context -> Model -> ( Model, Cmd Msg, OutMsg )
refresh context model =
    case ( context.route, model ) of
        ( NetWorth, NetWorthPage _ ) ->
            update context (GotNetWorthMsg NetWorthPage.Refresh) model

        ( Cashflow, CashflowPage _ ) ->
            update context (GotCashflowMsg CashflowPage.Refresh) model

        ( Investments, InvestmentsPage _ ) ->
            update context (GotInvestmentsMsg InvestmentsPage.Refresh) model

        _ ->
            init context (Just model)


type Msg
    = GotAccountsMsg AccountPage.Msg
    | GotTransactionsMsg TransactionsPage.Msg
    | GotAccountRegisterMsg AccountRegisterPage.Msg
    | GotNetWorthMsg NetWorthPage.Msg
    | GotCashflowMsg CashflowPage.Msg
    | GotInvestmentsMsg InvestmentsPage.Msg
    | GotSettingsMsg SettingsPage.Msg


type OutMsg
    = NoOutMsg
    | Navigate Route
    | SetTheme Mode
    | SelectLedger String


mapTransactionsOutMsg : TransactionsPage.OutMsg -> OutMsg
mapTransactionsOutMsg outMsg =
    case outMsg of
        TransactionsPage.NoOutMsg ->
            NoOutMsg


mapAccountRegisterOutMsg : AccountRegisterPage.OutMsg -> OutMsg
mapAccountRegisterOutMsg outMsg =
    case outMsg of
        AccountRegisterPage.NoOutMsg ->
            NoOutMsg

        AccountRegisterPage.Navigate route ->
            Navigate route


mapSettingsOutMsg : SettingsPage.OutMsg -> OutMsg
mapSettingsOutMsg outMsg =
    case outMsg of
        SettingsPage.SetTheme mode ->
            SetTheme mode

        SettingsPage.SelectLedger ledgerId ->
            SelectLedger ledgerId


update : Context -> Msg -> Model -> ( Model, Cmd Msg, OutMsg )
update context msg model =
    case ( msg, model ) of
        ( GotAccountsMsg subMsg, AccountsPage subModel ) ->
            let
                ( nextModel, subCmd, outMsg ) =
                    AccountPage.update
                        { env = context.env, ledgerId = context.ledgerId }
                        subMsg
                        subModel
            in
            ( AccountsPage nextModel
            , Cmd.map GotAccountsMsg subCmd
            , mapAccountOutMsg outMsg
            )

        ( GotTransactionsMsg subMsg, TransactionsPage subModel ) ->
            let
                ( nextModel, subCmd, outMsg ) =
                    TransactionsPage.update subMsg subModel
            in
            ( TransactionsPage nextModel
            , Cmd.map GotTransactionsMsg subCmd
            , mapTransactionsOutMsg outMsg
            )

        ( GotAccountRegisterMsg subMsg, AccountRegisterPage subModel ) ->
            let
                ( nextModel, subCmd, outMsg ) =
                    AccountRegisterPage.update subMsg subModel
            in
            ( AccountRegisterPage nextModel
            , Cmd.map GotAccountRegisterMsg subCmd
            , mapAccountRegisterOutMsg outMsg
            )

        ( GotNetWorthMsg subMsg, NetWorthPage subModel ) ->
            let
                ( nextModel, command ) =
                    NetWorthPage.update subMsg subModel
            in
            ( NetWorthPage nextModel, Cmd.map GotNetWorthMsg command, NoOutMsg )

        ( GotCashflowMsg subMsg, CashflowPage subModel ) ->
            let
                ( nextModel, command ) =
                    CashflowPage.update subMsg subModel
            in
            ( CashflowPage nextModel, Cmd.map GotCashflowMsg command, NoOutMsg )

        ( GotInvestmentsMsg subMsg, InvestmentsPage subModel ) ->
            let
                ( nextModel, command ) =
                    InvestmentsPage.update subMsg subModel
            in
            ( InvestmentsPage nextModel, Cmd.map GotInvestmentsMsg command, NoOutMsg )

        ( GotSettingsMsg subMsg, SettingsPage subModel ) ->
            let
                ( nextModel, subCmd, outMsg ) =
                    SettingsPage.update subMsg subModel
            in
            ( SettingsPage nextModel
            , Cmd.map GotSettingsMsg subCmd
            , mapSettingsOutMsg outMsg
            )

        _ ->
            ( model, Cmd.none, NoOutMsg )



-- VIEW


view : Context -> Model -> Element Msg
view context model =
    case ( context.route, model ) of
        ( AccountValue accountName, AccountsPage subModel ) ->
            Element.map GotAccountsMsg
                (AccountPage.valueView context.env accountName subModel)

        ( _, AccountsPage subModel ) ->
            Element.map GotAccountsMsg
                (AccountPage.view context.env subModel)

        ( _, TransactionsPage subModel ) ->
            Element.map GotTransactionsMsg
                (TransactionsPage.view context.env subModel)

        ( _, AccountRegisterPage subModel ) ->
            Element.map GotAccountRegisterMsg
                (AccountRegisterPage.view context.env subModel)

        ( _, NetWorthPage subModel ) ->
            Element.map GotNetWorthMsg (NetWorthPage.view context.env subModel)

        ( _, CashflowPage subModel ) ->
            Element.map GotCashflowMsg (CashflowPage.view context.env subModel)

        ( _, InvestmentsPage subModel ) ->
            Element.map GotInvestmentsMsg
                (InvestmentsPage.view context.env subModel)

        ( _, SettingsPage subModel ) ->
            Element.map GotSettingsMsg
                (SettingsPage.view context.env context.ledgers context.ledgerId subModel)
