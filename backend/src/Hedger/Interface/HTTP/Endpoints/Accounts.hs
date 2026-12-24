module Hedger.Interface.HTTP.Endpoints.Accounts (
    AccountsAPI,
    accountsServer,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Decimal (Decimal)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day)
import GHC.Generics (Generic)
import Servant

import Hledger.Data.Types qualified as Hledger

import Hedger.Application.AccountRegisterQuery (RegisterEntry (..), RegisterPageRequest (..))
import Hedger.Application.Accounts (
    AccountRegister (..),
    AccountTreeNode (..),
    AccountsTree (..),
    accountRegister,
    accountsTree,
 )
import Hedger.Application.AppM (Env)
import Hedger.Application.Common (SnapshotMetadata (..))
import Hedger.Application.PageRequest (mkDateRange)
import Hedger.Domain.Account qualified as Account
import Hedger.Domain.Error (AppError)
import Hedger.Interface.HTTP.Core.Common (
    CommodityQuantity (..),
    ResponseMetadata (..),
    accountTypeText,
    commodityQuantities,
    parseCanonicalAccountPath,
    parseDay,
    parseLimit,
    projectedCompletenessText,
    runAction,
    servantError,
    toResponseMetadata,
    valuationCompletenessText,
    valuedQuantities,
 )

-- DTO declaration
data AccountValuationDto = AccountValuationDto
    { asOf :: Day
    , commodity :: Text
    , directBalances :: [CommodityQuantity]
    , subtreeBalances :: [CommodityQuantity]
    , completeness :: Text
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON, FromJSON)

data AccountNodeDto = AccountNodeDto
    { path :: Text
    , name :: Text
    , accountType :: Maybe Text
    , hasChildren :: Bool
    , directBalances :: [CommodityQuantity]
    , subtreeBalances :: [CommodityQuantity]
    , valuation :: AccountValuationDto
    , children :: [AccountNodeDto]
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON, FromJSON)

data AccountsTreeResponse = AccountsTreeResponse
    { metadata :: ResponseMetadata
    , displayCommodity :: Text
    , accounts :: [AccountNodeDto]
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON, FromJSON)

data RegisterValueDto = RegisterValueDto
    { raw :: [CommodityQuantity]
    , display :: [CommodityQuantity]
    , completeness :: Text
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON, FromJSON)

data RegisterEntryDto = RegisterEntryDto
    { date :: Day
    , description :: Text
    , account :: Text
    , amount :: RegisterValueDto
    , balance :: RegisterValueDto
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON, FromJSON)

data AccountRegisterResponse = AccountRegisterResponse
    { metadata :: ResponseMetadata
    , displayCommodity :: Text
    , entries :: [RegisterEntryDto]
    , nextCursor :: Maybe Text
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (ToJSON, FromJSON)

-- API and server
type AccountsAPI =
    "accounts" :> "tree" :> QueryParam "commodity" Text :> Get '[JSON] AccountsTreeResponse
        :<|> ( "accounts"
                :> Capture
                    "account"
                    Text
                :> "register"
                :> QueryParam
                    "commodity"
                    Text
                :> QueryParam
                    "from"
                    Text
                :> QueryParam
                    "to"
                    Text
                :> QueryParam
                    "limit"
                    Text
                :> QueryParam
                    "cursor"
                    Text
                :> Get
                    '[ JSON
                     ]
                    AccountRegisterResponse
             )

accountsServer :: Env -> Maybe Text -> Server AccountsAPI
accountsServer env requestId =
    (\commodity -> runAction env requestId (toAccountsTree <$> accountsTree commodity))
        :<|> ( \account commodity from to limit cursor ->
                case mkRegisterPageRequest account commodity from to limit cursor of
                    Left err -> throwError (servantError requestId err)
                    Right request ->
                        runAction
                            env
                            requestId
                            (toAccountRegisterResponse <$> accountRegister request)
             )

mkRegisterPageRequest ::
    Text ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    Either AppError RegisterPageRequest
mkRegisterPageRequest account commodity from to limit cursor = do
    accountPath <- parseCanonicalAccountPath account
    start <- parseDay from
    end <- parseDay to
    dateRange <- mkDateRange start end
    limitValue <- parseLimit limit
    pure $
        RegisterPageRequest
            { account = accountPath
            , commodity
            , dateRange
            , limit = limitValue
            , cursor
            }

-- Mapper: domain <-> DTO
toAccountsTree :: AccountsTree -> AccountsTreeResponse
toAccountsTree value =
    AccountsTreeResponse
        { metadata = toResponseMetadata value.metadata
        , displayCommodity = value.displayCommodity
        , accounts =
            toAccountNode value.negligible value.displayCommodity value.metadata.asOfDay
                <$> value.accounts
        }

toAccountNode :: Decimal -> Text -> Day -> AccountTreeNode -> AccountNodeDto
toAccountNode negligible displayCommodity valuationDate account =
    AccountNodeDto
        { path = account.path
        , name = account.name
        , accountType = accountTypeText <$> account.accountType
        , hasChildren = account.hasChildren
        , directBalances = commodityQuantities account.directBalances
        , subtreeBalances = commodityQuantities account.subtreeBalances
        , valuation = valuationDto negligible displayCommodity valuationDate account.valuation
        , children = toAccountNode negligible displayCommodity valuationDate <$> account.children
        }

valuationDto :: Decimal -> Text -> Day -> Account.ValuedBalances -> AccountValuationDto
valuationDto negligible displayCommodity valuationDate valued =
    AccountValuationDto
        { asOf = valuationDate
        , commodity = displayCommodity
        , directBalances = valuedQuantities negligible displayCommodity valued.directBalance
        , subtreeBalances = valuedQuantities negligible displayCommodity valued.subtreeBalance
        , completeness = valuationCompletenessText valued.completeness
        }

toAccountRegisterResponse :: AccountRegister -> AccountRegisterResponse
toAccountRegisterResponse value =
    AccountRegisterResponse
        { metadata = toResponseMetadata value.metadata
        , displayCommodity = value.displayCommodity
        , entries = toRegisterEntries value.negligible value.displayCommodity value.entries
        , nextCursor = value.nextCursor
        }

toRegisterEntries :: Decimal -> Text -> [RegisterEntry] -> [RegisterEntryDto]
toRegisterEntries negligible displayCommodity =
    fmap (toRegisterEntry negligible displayCommodity)

toRegisterEntry :: Decimal -> Text -> RegisterEntry -> RegisterEntryDto
toRegisterEntry
    negligible
    displayCommodity
    RegisterEntry
        { rawItem = raw
        , displayItem = valued
        , matchedAccounts
        } =
        RegisterEntryDto
            { date = valuedTransaction.tdate
            , description = valuedTransaction.tdescription
            , account = Text.intercalate ", " matchedAccounts
            , amount = valueDto negligible displayCommodity rawAmount valuedAmount
            , balance = valueDto negligible displayCommodity rawBalance valuedBalance
            }
      where
        (_, valuedTransaction, _, _, rawAmount, rawBalance) = raw
        (_, _, _, _, valuedAmount, valuedBalance) = valued

valueDto :: Decimal -> Text -> Hledger.MixedAmount -> Hledger.MixedAmount -> RegisterValueDto
valueDto negligible displayCommodity rawAmount valuedAmount =
    RegisterValueDto
        { raw = commodityQuantities rawAmount
        , display = valuedQuantities negligible displayCommodity valuedAmount
        , completeness = projectedCompletenessText displayCommodity valuedAmount
        }
