module Hedger.Interface.HTTP.Endpoints.Investments (
    InvestmentsAPI,
    investmentsServer,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Time (Day)
import GHC.Generics (Generic)
import Servant

import Hedger.Application.AppM (Env)
import Hedger.Application.Investments qualified as Investments
import Hedger.Domain.Error (AppError)
import Hedger.Domain.Investment qualified as Investment
import Hedger.Domain.InvestmentPerformance qualified as Performance
import Hedger.Domain.Period (dayKey)
import Hedger.Interface.HTTP.Core.Common (
    Money,
    ResponseMetadata,
    decimalText,
    granularityText,
    investmentCompletenessText,
    moneyText,
    parseGranularity,
    runAction,
    servantError,
    toResponseMetadata,
 )

-- DTO declaration
data InvestmentsRequestDto = InvestmentsRequestDto
    { granularity :: Text
    , displayCommodity :: Maybe Text
    , accountPrefix :: Maybe Text
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

data InvestmentSummaryDto = InvestmentSummaryDto
    { marketValue :: Maybe Text
    , purchaseCost :: Maybe Text
    , gainLoss :: Maybe Text
    , xirr :: Maybe Text
    , attributedIncome :: Maybe Text
    , retainedIncome :: Maybe Text
    , realisedGain :: Maybe Text
    , fees :: Maybe Text
    , netContribution :: Maybe Text
    , totalProfit :: Maybe Text
    , completeness :: Text
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

data InvestmentPointDto = InvestmentPointDto
    { period :: Text
    , startDate :: Day
    , marketValue :: Maybe Text
    , purchaseCost :: Maybe Text
    , gainLoss :: Maybe Text
    , xirr :: Maybe Text
    , attributedIncome :: Maybe Text
    , retainedIncome :: Maybe Text
    , realisedGain :: Maybe Text
    , fees :: Maybe Text
    , netContribution :: Maybe Text
    , totalProfit :: Maybe Text
    , completeness :: Text
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

data InvestmentBreadcrumbDto = InvestmentBreadcrumbDto
    { account :: Text
    , label :: Text
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

-- | The row for what no child account owns has neither an account nor an asset class.
data InvestmentChildDto = InvestmentChildDto
    { account :: Maybe Text
    , label :: Text
    , summary :: InvestmentSummaryDto
    , hasChildren :: Bool
    , assetClass :: Maybe Text
    , allocationPercentage :: Maybe Text
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

data InvestmentWarningDto = InvestmentWarningDto
    { kind :: Text
    , account :: Maybe Text
    , message :: Text
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

data AssetClassAllocationDto = AssetClassAllocationDto
    { assetClass :: Text
    , marketValue :: Maybe Text
    , currentPercentage :: Maybe Text
    , targetPercentage :: Maybe Text
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

data InvestmentsResponse = InvestmentsResponse
    { metadata :: ResponseMetadata
    , displayCommodity :: Text
    , granularity :: Text
    , accountPrefix :: Maybe Text
    , summary :: InvestmentSummaryDto
    , timeline :: [InvestmentPointDto]
    , breadcrumbs :: [InvestmentBreadcrumbDto]
    , children :: [InvestmentChildDto]
    , assetClassAllocations :: [AssetClassAllocationDto]
    , warnings :: [InvestmentWarningDto]
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON)

-- API and server
type InvestmentsAPI =
    "investments"
        :> "query"
        :> ReqBody '[JSON] InvestmentsRequestDto
        :> Post
            '[JSON]
            InvestmentsResponse

investmentsServer :: Env -> Maybe Text -> Server InvestmentsAPI
investmentsServer env requestId request =
    case toRequest request of
        Left err -> throwError (servantError requestId err)
        Right parsed -> runAction env requestId (toResponse <$> Investments.investments parsed)

-- Mapper: domain <-> DTO
toRequest :: InvestmentsRequestDto -> Either AppError Investments.InvestmentsRequest
toRequest request = do
    granularity <- parseGranularity request.granularity
    pure
        Investments.InvestmentsRequest
            { granularity
            , displayCommodity = request.displayCommodity
            , accountPrefix = request.accountPrefix
            }

toResponse :: Investments.InvestmentsReport -> InvestmentsResponse
toResponse report =
    InvestmentsResponse
        { metadata = toResponseMetadata report.metadata
        , displayCommodity = report.displayCommodity
        , granularity = granularityText report.granularity
        , accountPrefix = report.accountPrefix
        , summary = toSummary money report.summary
        , timeline = fmap (toPoint money) report.timeline
        , breadcrumbs = fmap toBreadcrumb report.breadcrumbs
        , children = fmap (toChild money) report.children
        , assetClassAllocations = fmap (toAssetClassAllocation money) report.assetClassAllocations
        , warnings = fmap toWarning report.warnings
        }
  where
    money = moneyText report.negligible

toSummary :: Money -> Performance.InvestmentSummary -> InvestmentSummaryDto
toSummary money value =
    InvestmentSummaryDto
        { marketValue = money <$> Performance.summaryMarketValue value
        , purchaseCost = money <$> Performance.summaryPurchaseCost value
        , gainLoss = money <$> Performance.summaryGainLoss value
        , xirr = decimalText <$> Performance.summaryXirr value
        , attributedIncome = money <$> Performance.summaryAttributedIncome value
        , retainedIncome = money <$> Performance.summaryRetainedIncome value
        , realisedGain = money <$> Performance.summaryRealisedGain value
        , fees = money <$> Performance.summaryFees value
        , netContribution = money <$> Performance.summaryNetContribution value
        , totalProfit = money <$> Performance.summaryTotalProfit value
        , completeness = investmentCompletenessText (Performance.summaryCompleteness value)
        }

toPoint :: Money -> Investments.InvestmentPoint -> InvestmentPointDto
toPoint money value =
    let summary = toSummary money value.summary
     in InvestmentPointDto
            { period = value.period
            , startDate = value.startDate
            , marketValue = summary.marketValue
            , purchaseCost = summary.purchaseCost
            , gainLoss = summary.gainLoss
            , xirr = summary.xirr
            , attributedIncome = summary.attributedIncome
            , retainedIncome = summary.retainedIncome
            , realisedGain = summary.realisedGain
            , fees = summary.fees
            , netContribution = summary.netContribution
            , totalProfit = summary.totalProfit
            , completeness = summary.completeness
            }

toBreadcrumb :: Investments.InvestmentBreadcrumb -> InvestmentBreadcrumbDto
toBreadcrumb value = InvestmentBreadcrumbDto{account = value.account, label = value.label}

toChild :: Money -> Investments.InvestmentChild -> InvestmentChildDto
toChild money value =
    InvestmentChildDto
        { account
        , label
        , summary = toSummary money value.summary
        , hasChildren = value.hasChildren
        , assetClass = assetClassText <$> value.assetClass
        , allocationPercentage = decimalText <$> value.allocationPercentage
        }
  where
    (account, label) =
        case value.row of
            Performance.ChildAccount name -> (Just name, Investments.accountLabel name)
            Performance.NotAttributed -> (Nothing, "Not attributed")

toAssetClassAllocation :: Money -> Investments.AssetClassAllocation -> AssetClassAllocationDto
toAssetClassAllocation money value =
    AssetClassAllocationDto
        { assetClass = assetClassText value.assetClass
        , marketValue = money <$> value.marketValue
        , currentPercentage = decimalText <$> value.currentPercentage
        , targetPercentage = decimalText <$> value.targetPercentage
        }

assetClassText :: Investment.AssetClass -> Text
assetClassText assetClass =
    case assetClass of
        Investment.Equity -> "equity"
        Investment.Debt -> "debt"
        Investment.Cash -> "cash"
        Investment.Gold -> "gold"
        Investment.Hybrid -> "hybrid"
        Investment.Property -> "property"
        Investment.Other -> "other"

toWarning :: Performance.InvestmentWarning -> InvestmentWarningDto
toWarning (Performance.InvestmentWarning kind account) =
    let (kindText, message) = renderWarning kind
     in InvestmentWarningDto{kind = kindText, account = account, message = message}

renderWarning :: Performance.WarningKind -> (Text, Text)
renderWarning kind =
    case kind of
        Performance.MissingPrice commodity symbol ->
            ("missing-price", "No " <> commodity <> " price for " <> symbol <> ".")
        Performance.MissingPastPrice commodity symbol day ->
            ( "missing-past-price"
            , "No "
                <> commodity
                <> " price for "
                <> symbol
                <> " on or before "
                <> dayKey day
                <> ", when it was paid or received."
            )
        Performance.MissingCost symbol ->
            ("missing-cost", "No complete acquisition cost for " <> symbol <> ".")
        Performance.SoldMoreThanHeld symbol ->
            ( "sold-more-than-held"
            , "More "
                <> symbol
                <> " was taken out than had been put in, so its cost is unknown until"
                <> " the holding is covered."
            )
        Performance.UnmappedIncomeAccount income ->
            ( "unmapped-income"
            , "Income from "
                <> income
                <> " counts as money put in until it is mapped to an investment account."
            )
        Performance.UnmappedGainAccount income ->
            ( "unmapped-gain"
            , "Income from " <> income <> " counts as a realised gain until it is mapped."
            )
        Performance.ForeignCost commodity symbol ->
            ( "foreign-cost"
            , "Acquisition cost in "
                <> symbol
                <> " cannot be reported as historical "
                <> commodity
                <> " cost."
            )
        Performance.UnresolvedReturn ->
            ( "unresolved-return"
            , "The internal rate of return could not be resolved (no unique or convergent rate)."
            )
