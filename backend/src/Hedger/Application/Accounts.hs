module Hedger.Application.Accounts (
    AccountTreeNode (..),
    AccountsTree (..),
    AccountRegister (..),
    accountsTree,
    accountRegister,
) where

import Control.Monad.Except (throwError)
import Control.Monad.Reader (asks)
import Data.Decimal (Decimal)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day)

import Hledger.Data.Types qualified as Hledger

import Hedger.Application.AccountRegisterQuery (RegisterPageRequest (..))
import Hedger.Application.AccountRegisterQuery qualified as AccountRegisterQuery
import Hedger.Application.AppM (AppM, Env (..), SnapshotContext (..), requireSnapshot)
import Hedger.Application.Common (SnapshotMetadata, metadataFor)
import Hedger.Config (Config (..))
import Hedger.Domain.Account qualified as Account
import Hedger.Domain.Snapshot (Snapshot (..), accountTypeOf)

data AccountTreeNode = AccountTreeNode
    { path :: Text
    , name :: Text
    , accountType :: Maybe Hledger.AccountType
    , hasChildren :: Bool
    , directBalances :: Hledger.MixedAmount
    , subtreeBalances :: Hledger.MixedAmount
    , valuation :: Account.ValuedBalances
    , children :: [AccountTreeNode]
    }

data AccountsTree = AccountsTree
    { metadata :: SnapshotMetadata
    , accounts :: [AccountTreeNode]
    , displayCommodity :: Text
    , negligible :: Decimal
    }

data AccountRegister = AccountRegister
    { metadata :: SnapshotMetadata
    , displayCommodity :: Text
    , negligible :: Decimal
    , entries :: [AccountRegisterQuery.RegisterEntry]
    , nextCursor :: Maybe Text
    }

accountsTree :: Maybe Text -> AppM AccountsTree
accountsTree requestedCommodity = do
    snapshotContext <- requireSnapshot
    configuredCommodity <- asks (.config.defaultDisplayCommodity)
    let snapshot = snapshotContext.snapshot
        responseMetadata = metadataFor snapshotContext
        displayCommodity = fromMaybe configuredCommodity (nonEmpty requestedCommodity)
        asOfDay = snapshotContext.asOfDay
        valuationContext =
            Account.mkValuationContext snapshot.journal displayCommodity asOfDay
    pure
        AccountsTree
            { metadata = responseMetadata
            , accounts =
                toAccountTreeNode snapshot asOfDay valuationContext <$> snapshot.accountTree.asubs
            , displayCommodity
            , negligible = Account.negligibleIn snapshot displayCommodity
            }

toAccountTreeNode ::
    Snapshot ->
    Day ->
    Account.ValuationContext ->
    Hledger.Account Hledger.BalanceData ->
    AccountTreeNode
toAccountTreeNode snapshot asOfDay valuationContext account =
    AccountTreeNode
        { path = account.aname
        , name = accountLeafName account.aname
        , accountType = accountTypeOf snapshot account.aname
        , hasChildren = not (null account.asubs)
        , directBalances = direct
        , subtreeBalances = subtree
        , valuation = Account.valueBalances valuationContext direct subtree
        , children = toAccountTreeNode snapshot asOfDay valuationContext <$> account.asubs
        }
  where
    balance = balanceDataThrough asOfDay account.adata
    direct = Hledger.bdexcludingsubs balance
    subtree = Hledger.bdincludingsubs balance

{- | An account that only has later postings stays in the tree with a zero
balance, so that its register can still be opened.
-}
balanceDataThrough :: Day -> Hledger.PeriodData Hledger.BalanceData -> Hledger.BalanceData
balanceDataThrough day periodData =
    foldMap id (periodData.pdpre : Map.elems (Map.takeWhileAntitone (<= day) periodData.pdperiods))

accountLeafName :: Text -> Text
accountLeafName name =
    case Text.splitOn ":" name of
        [] -> name
        components -> last components

accountRegister :: RegisterPageRequest -> AppM AccountRegister
accountRegister request = do
    snapshotContext <- requireSnapshot
    configuredCommodity <- asks (.config.defaultDisplayCommodity)
    let snapshot = snapshotContext.snapshot
        responseMetadata = metadataFor snapshotContext
        resolvedCommodity = fromMaybe configuredCommodity (nonEmpty request.commodity)
    page <-
        either throwError pure $
            AccountRegisterQuery.registerPage
                snapshot{revision = snapshotContext.ledgerId <> ":" <> snapshot.revision}
                resolvedCommodity
                request
    pure
        AccountRegister
            { metadata = responseMetadata
            , displayCommodity = resolvedCommodity
            , negligible = Account.negligibleIn snapshot resolvedCommodity
            , entries = page.entries
            , nextCursor = page.nextCursor
            }

nonEmpty :: Maybe Text -> Maybe Text
nonEmpty value = do
    text <- value
    if Text.null text
        then Nothing
        else Just text
