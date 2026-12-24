module Hedger.Domain.Snapshot (
    Snapshot (journal, transactions, accountTree, latestJournalDate, revision),
    mkSnapshot,
    accountTypeOf,
    isCurrency,
) where

import Control.Applicative ((<|>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (Day)

import Hledger.Data.Account qualified as HledgerAccount
import Hledger.Data.Amount qualified as HledgerAmount
import Hledger.Data.Currency qualified as HledgerCurrency
import Hledger.Data.Journal qualified as HledgerJournal
import Hledger.Data.Posting qualified as HledgerPosting
import Hledger.Data.Types qualified as Hledger

data Snapshot = Snapshot
    { journal :: Hledger.Journal
    , transactions :: [Hledger.Transaction]
    , accountTree :: Hledger.Account Hledger.BalanceData
    , latestJournalDate :: Maybe Day
    -- ^ The latest transaction or posting date.
    , revision :: Text
    , accountTypes :: Map Hledger.AccountName Hledger.AccountType
    , currencies :: Set Hledger.CommoditySymbol
    -- ^ Commodities the journal itself uses as money.
    , pricedCommodities :: Set Hledger.CommoditySymbol
    }

-- | Derive every journal-dependent view when the snapshot is constructed.
mkSnapshot :: Hledger.Journal -> Text -> Snapshot
mkSnapshot source revision =
    Snapshot
        { journal = source
        , transactions = records
        , accountTree = HledgerAccount.accountFromPostings postingDate postings
        , latestJournalDate = HledgerJournal.journalLastDay False source
        , revision = revision
        , accountTypes
        , currencies = heldAsCash <> Set.fromList (fmap snd prices)
        , pricedCommodities = Set.fromList (fmap fst prices)
        }
  where
    records = source.jtxns
    postings = concatMap Hledger.tpostings records
    accountTypes =
        Map.mapMaybe id $
            Map.fromSet
                (HledgerJournal.journalAccountType source)
                (Set.fromList (fmap (.paccount) postings))
    heldAsCash =
        Set.fromList
            [ amount.acommodity
            | posting <- postings
            , Map.lookup posting.paccount accountTypes == Just Hledger.Cash
            , amount <- HledgerAmount.amountsRaw posting.pamount
            , amount.aquantity /= 0
            ]
    -- Each priced commodity with the commodity of its price. Costs that hledger
    -- inferred to balance a transaction are left out: in a purchase written
    -- without a price, it may be the money that receives the cost.
    prices =
        [ (directive.pdcommodity, directive.pdamount.acommodity)
        | directive <- source.jpricedirectives
        ]
            <> [ (amount.acommodity, priceCommodity cost)
               | posting <- postings
               , amount <-
                    HledgerAmount.amountsRaw (HledgerPosting.originalPosting posting).pamount
               , Just cost <- [amount.acost]
               ]
    priceCommodity = \case
        Hledger.UnitCost price -> price.acommodity
        Hledger.TotalCost price -> price.acommodity
    postingDate posting = posting.pdate <|> (Hledger.tdate <$> posting.ptransaction)

{- | The one answer to what kind of account this is: its declared type, else the
nearest declared parent's, else what hledger infers from the name.
-}
accountTypeOf :: Snapshot -> Hledger.AccountName -> Maybe Hledger.AccountType
accountTypeOf snapshot name =
    Map.lookup name snapshot.accountTypes
        <|> HledgerJournal.journalAccountType snapshot.journal name

{- | Whether a commodity is money rather than something owned. The journal's own
use decides; the table of known currencies only settles commodities that are
never priced, because a security's ticker can equal a currency code.
-}
isCurrency :: Snapshot -> Hledger.CommoditySymbol -> Bool
isCurrency snapshot commodity =
    commodity `Set.member` snapshot.currencies
        || (commodity `Set.notMember` snapshot.pricedCommodities && isKnownCurrency)
  where
    isKnownCurrency =
        isJust (HledgerCurrency.currencyCodeToSymbol commodity)
            || isJust (HledgerCurrency.currencySymbolToCode commodity)

instance Show Snapshot where
    show snapshot = "Snapshot{revision=" <> show snapshot.revision <> "}"
