module Hedger.Application.Investments (
    InvestmentsRequest (..),
    InvestmentPoint (..),
    InvestmentBreadcrumb (..),
    InvestmentChild (..),
    AssetClassAllocation (..),
    InvestmentsReport (..),
    investments,
    accountLabel,
) where

import Control.Monad.Except (throwError)
import Control.Monad.Reader (asks)
import Data.Decimal (Decimal)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day)

import Hledger.Data.AccountName qualified as HledgerAccountName

import Hedger.Application.AppM (AppM, Env (..), SnapshotContext (..), requireSnapshot)
import Hedger.Application.Common (SnapshotMetadata, metadataFor)
import Hedger.Application.Granularity (Granularity, cadenceFor)
import Hedger.Config (Config (..))
import Hedger.Domain.Account (negligibleIn)
import Hedger.Domain.Investment qualified as Investment
import Hedger.Domain.InvestmentPerformance (
    InvestmentRow (..),
    InvestmentSummary,
    InvestmentWarning,
    childrenOf,
    firstInvestmentDay,
    investmentAccountsAt,
    isInvested,
    prepareInvestmentPerformance,
    reportPeriods,
    summariesAtPrepared,
    summaryAtPrepared,
    summaryMarketValue,
    summaryRowsAt,
    summaryWarnings,
    validateScope,
 )
import Hedger.Domain.Period (lastMaybe)
import Hedger.Domain.Snapshot (throughDay)

data InvestmentsRequest = InvestmentsRequest
    { granularity :: Granularity
    , displayCommodity :: Maybe Text
    , accountPrefix :: Maybe Text
    }

data InvestmentPoint = InvestmentPoint
    { period :: Text
    , startDate :: Day
    , summary :: InvestmentSummary
    }

data InvestmentBreadcrumb = InvestmentBreadcrumb
    { account :: Text
    , label :: Text
    }

data InvestmentChild = InvestmentChild
    { row :: InvestmentRow
    , summary :: InvestmentSummary
    , hasChildren :: Bool
    , assetClass :: Maybe Investment.AssetClass
    , allocationPercentage :: Maybe Decimal
    }

data AssetClassAllocation = AssetClassAllocation
    { assetClass :: Investment.AssetClass
    , marketValue :: Maybe Decimal
    , currentPercentage :: Maybe Decimal
    , targetPercentage :: Maybe Decimal
    }

data InvestmentsReport = InvestmentsReport
    { metadata :: SnapshotMetadata
    , displayCommodity :: Text
    , negligible :: Decimal
    , granularity :: Granularity
    , accountPrefix :: Maybe Text
    , summary :: InvestmentSummary
    , timeline :: [InvestmentPoint]
    , breadcrumbs :: [InvestmentBreadcrumb]
    , children :: [InvestmentChild]
    , assetClassAllocations :: [AssetClassAllocation]
    , warnings :: [InvestmentWarning]
    }

{- | Assemble the investments screen payload from the domain calculation. The
calculation lives in "Hedger.Domain.InvestmentPerformance"; this use case only
resolves inputs, projects the results into UI read-models, and attaches
snapshot metadata.
-}
investments :: InvestmentsRequest -> AppM InvestmentsReport
investments request = do
    snapshotContext <- requireSnapshot
    config <- asks (.config)
    scope <- either throwError pure (validateScope request.accountPrefix)
    let latest = snapshotContext.asOfDay
        cadence = cadenceFor config.fiscalYearStartMonth request.granularity
        commodity = fromMaybe config.defaultDisplayCommodity (request.displayCommodity >>= nonEmpty)
        negligible = negligibleIn (throughDay latest snapshotContext.snapshot) commodity
        performance =
            prepareInvestmentPerformance
                snapshotContext.snapshot
                latest
                config.assetClassMappings
                config.investmentMappings
                commodity
        periods =
            maybe
                []
                (\firstDay -> reportPeriods cadence firstDay latest)
                (firstInvestmentDay performance scope)
        points =
            zipWith
                (\(period, startDate, _) summary -> InvestmentPoint{period, startDate, summary})
                periods
                (summariesAtPrepared performance scope [end | (_, _, end) <- periods])
        -- The timeline ends on the as-of day, so its last point is the current summary.
        current = maybe (summaryAtPrepared performance scope latest) (.summary) (lastMaybe points)
        portfolio
            | isNothing scope = current
            | otherwise = summaryAtPrepared performance Nothing latest
        accounts = investmentAccountsAt performance scope latest
        childReport (row, summary) =
            InvestmentChild
                { row
                , summary
                , hasChildren =
                    case row of
                        ChildAccount child -> not (null (childrenOf (Just child) accounts))
                        NotAttributed -> False
                , assetClass =
                    case row of
                        ChildAccount child ->
                            Just (Investment.assetClassForAccount child config.assetClassMappings)
                        NotAttributed -> Nothing
                , allocationPercentage =
                    allocationPercentage
                        negligible
                        (summaryMarketValue current)
                        (summaryMarketValue summary)
                }
    pure
        InvestmentsReport
            { metadata = metadataFor snapshotContext
            , displayCommodity = commodity
            , negligible
            , granularity = request.granularity
            , accountPrefix = scope
            , summary = current
            , timeline = points
            , breadcrumbs = breadcrumbsFor scope
            , children =
                case summaryRowsAt performance scope latest of
                    [(NotAttributed, _)] -> []
                    rows -> fmap childReport rows
            , assetClassAllocations =
                assetClassAllocations
                    negligible
                    (\account -> summaryAtPrepared performance (Just account) latest)
                    (summaryMarketValue portfolio)
                    config.assetClassMappings
            , warnings = summaryWarnings current
            }

assetClassAllocations ::
    Decimal ->
    (Text -> InvestmentSummary) ->
    Maybe Decimal ->
    Investment.AssetClassMappings ->
    [AssetClassAllocation]
assetClassAllocations negligible summaryFor total mappings = fmap allocationFor configuredClasses
  where
    configured = Investment.assetClassMappingsList mappings
    configuredClasses = List.nub (fmap (.assetClass) configured)
    allocationFor assetClass =
        let matching = filter ((== assetClass) . (.assetClass)) configured
            values =
                [ marketValueOf (summaryFor (Investment.assetAccountText prefix))
                | mapping <- matching
                , prefix <- NonEmpty.toList mapping.accountPrefixes
                ]
            value = sum <$> sequence values
            targets = mapMaybe (.targetPercentage) matching
         in AssetClassAllocation
                { assetClass
                , marketValue = value
                , currentPercentage = allocationPercentage negligible total value
                , targetPercentage =
                    if null targets
                        then Nothing
                        else Just (sum (Investment.percentageValue <$> targets))
                }

    marketValueOf summary
        | isInvested summary = summaryMarketValue summary
        | otherwise = Just 0

breadcrumbsFor :: Maybe Text -> [InvestmentBreadcrumb]
breadcrumbsFor Nothing = []
breadcrumbsFor (Just scope) =
    [ InvestmentBreadcrumb (Text.intercalate ":" (take index parts)) part
    | (index, part) <- zip [1 ..] parts
    ]
  where
    parts = HledgerAccountName.accountNameComponents scope

accountLabel :: Text -> Text
accountLabel name = fromMaybe name (lastMaybe (HledgerAccountName.accountNameComponents name))

nonEmpty :: Text -> Maybe Text
nonEmpty value
    | Text.null (Text.strip value) = Nothing
    | otherwise = Just (Text.strip value)

allocationPercentage :: Decimal -> Maybe Decimal -> Maybe Decimal -> Maybe Decimal
allocationPercentage negligible parentValue childValue = do
    total <- parentValue
    value <- childValue
    if abs total < negligible
        then Nothing
        else Just (value / total * 100)
