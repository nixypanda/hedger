module Main (
    main,
) where

import Test.Tasty (defaultMain, testGroup)

import Hedger.Application.AccountRegisterQuerySpec (accountRegisterQuerySpec)
import Hedger.Application.AnalyticsSpec (analyticsSpec)
import Hedger.Application.AppMSpec (appMSpec)
import Hedger.Application.EventsSpec (eventsSpec)
import Hedger.Application.Internal.CursorSpec (cursorSpec)
import Hedger.Application.TransactionQuerySpec (transactionQuerySpec)
import Hedger.Config.HostSpec (hostSpec)
import Hedger.ConfigSpec (configSpec)
import Hedger.Domain.AccountSpec (accountSpec)
import Hedger.Domain.ActivityEventSpec (activityEventSpec)
import Hedger.Domain.ActivitySpec (activitySpec)
import Hedger.Domain.CashflowSpec (cashflowSpec)
import Hedger.Domain.InvestmentPerformanceLawsSpec (investmentPerformanceLawsSpec)
import Hedger.Domain.InvestmentPerformanceSpec (investmentsSpec)
import Hedger.Domain.InvestmentSpec (investmentSpec)
import Hedger.Domain.NetWorthSpec (netWorthSpec)
import Hedger.Domain.PeriodSpec (periodSpec)
import Hedger.Domain.TransactionSpec (transactionSpec)
import Hedger.Domain.ValuationSpec (valuationSpec)
import Hedger.Domain.XirrSpec (xirrSpec)
import Hedger.Infrastructure.JournalWatcherSpec (journalWatcherSpec)
import Hedger.Infrastructure.SnapshotStoreSpec (snapshotStoreSpec)
import Hedger.Interface.HTTP.APISpec (apiSpec)
import Hedger.Interface.HTTP.Core.CommonSpec (commonSpec)
import Hedger.Interface.HTTP.Endpoints.EventsSpec (httpEventsSpec)
import Hedger.Interface.HTTP.StaticSpec (staticSpec)
import Hedger.Runtime.ServerSpec (serverSpec)

main :: IO ()
main =
    defaultMain $
        testGroup
            "hedger"
            [ hostSpec
            , configSpec
            , httpEventsSpec
            , investmentsSpec
            , investmentPerformanceLawsSpec
            , investmentSpec
            , netWorthSpec
            , activityEventSpec
            , activitySpec
            , cashflowSpec
            , snapshotStoreSpec
            , journalWatcherSpec
            , transactionSpec
            , cursorSpec
            , transactionQuerySpec
            , apiSpec
            , commonSpec
            , eventsSpec
            , staticSpec
            , serverSpec
            , periodSpec
            , accountSpec
            , valuationSpec
            , xirrSpec
            , appMSpec
            , accountRegisterQuerySpec
            , analyticsSpec
            ]
