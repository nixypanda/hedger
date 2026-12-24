module Hedger.Domain.Snapshot (
    Snapshot (journal, transactions, accountTree, revision),
    mkSnapshot,
    asOf,
    throughDay,
    postedThrough,
    postedOn,
    accountTypeOf,
    withGainAccounts,
    hasOwnPostingDates,
    postingDays,
    isCurrency,
) where

import Control.Applicative ((<|>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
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

import Hedger.Domain.Internal.Currency (isCurrencyCode)

data Snapshot = Snapshot
    { journal :: Hledger.Journal
    , transactions :: [Hledger.Transaction]
    , accountTree :: Hledger.Account Hledger.BalanceData
    , revision :: Text
    , accountTypes :: Map Hledger.AccountName Hledger.AccountType
    , moneySince :: Map Hledger.CommoditySymbol Day
    -- ^ When the journal first uses each commodity as money.
    , pricedSince :: Map Hledger.CommoditySymbol Day
    , entryDays :: Set Day
    -- ^ Every posting date and market price date.
    , ownPostingDates :: Set Integer
    -- ^ Index of every transaction with a posting dated differently from it.
    }

-- | Derive every journal-dependent view when the snapshot is constructed.
mkSnapshot :: Hledger.Journal -> Text -> Snapshot
mkSnapshot source revision =
    Snapshot
        { journal = source
        , transactions = records
        , accountTree = accountTreeFrom records
        , revision = revision
        , accountTypes
        , moneySince =
            Map.fromListWith min (heldAsMoney <> [(money, day) | (_, money, day) <- prices])
        , pricedSince = Map.fromListWith min [(priced, day) | (priced, _, day) <- prices]
        , entryDays =
            Set.fromList (fmap fst datedPostings <> fmap (.pddate) source.jpricedirectives)
        , ownPostingDates =
            Set.fromList
                [ transaction.tindex
                | transaction <- records
                , any ((/= transaction.tdate) . postedOn transaction) transaction.tpostings
                ]
        }
  where
    records = source.jtxns
    datedPostings =
        [ (postedOn transaction posting, posting)
        | transaction <- records
        , posting <- transaction.tpostings
        ]
    accountTypes =
        Map.mapMaybe id $
            Map.fromSet
                (HledgerJournal.journalAccountType source)
                (Set.fromList (fmap ((.paccount) . snd) datedPostings))
    -- Shares borrowed on margin are owed as well, so a debt only counts in a
    -- commodity that could be money.
    heldAsMoney =
        [ (amount.acommodity, day)
        | (day, posting) <- datedPostings
        , Just kind <- [Map.lookup posting.paccount accountTypes]
        , kind `elem` [Hledger.Cash, Hledger.Liability]
        , amount <- HledgerAmount.amountsRaw posting.pamount
        , kind == Hledger.Cash || isCurrencyCode amount.acommodity
        , amount.aquantity /= 0
        ]
    -- Each priced commodity with the commodity of its price. Costs that hledger
    -- inferred to balance a transaction are left out: in a purchase written
    -- without a price, it may be the money that receives the cost.
    prices =
        [ (directive.pdcommodity, directive.pdamount.acommodity, directive.pddate)
        | directive <- source.jpricedirectives
        ]
            <> [ (amount.acommodity, priceCommodity cost, day)
               | (day, posting) <- datedPostings
               , amount <-
                    HledgerAmount.amountsRaw (HledgerPosting.originalPosting posting).pamount
               , Just cost <- [amount.acost]
               ]
    priceCommodity = \case
        Hledger.UnitCost price -> price.acommodity
        Hledger.TotalCost price -> price.acommodity

{- | The day the ledger's figures describe, given today's date: the latest
posting or market price that is not in the future. Without one it is today.
-}
asOf :: Day -> Snapshot -> Day
asOf today snapshot = fromMaybe today (Set.lookupLE today snapshot.entryDays)

{- | The ledger as it stood at the end of a day. Later postings and market prices
are gone, and so is what they say about which commodities are money.
-}
throughDay :: Day -> Snapshot -> Snapshot
throughDay day snapshot
    | all (<= day) (Set.lookupMax snapshot.entryDays) = snapshot
    | otherwise =
        snapshot
            { journal =
                snapshot.journal
                    { Hledger.jtxns = records
                    , Hledger.jpricedirectives =
                        filter ((<= day) . (.pddate)) snapshot.journal.jpricedirectives
                    }
            , transactions = records
            , accountTree = accountTreeFrom records
            , moneySince = Map.filter (<= day) snapshot.moneySince
            , pricedSince = Map.filter (<= day) snapshot.pricedSince
            , entryDays = Set.takeWhileAntitone (<= day) snapshot.entryDays
            }
  where
    records = postedThrough day snapshot.transactions

{- | Only the postings dated up to a day. The rest of a transaction may be dated
later, so what is left of it need not balance.
-}
postedThrough :: Day -> [Hledger.Transaction] -> [Hledger.Transaction]
postedThrough day = filter (not . null . (.tpostings)) . fmap posted
  where
    posted transaction
        | all isPosted transaction.tpostings = transaction
        | otherwise = transaction{Hledger.tpostings = filter isPosted transaction.tpostings}
      where
        isPosted posting = postedOn transaction posting <= day

{- | A posting's own date, else its transaction's. hledger's version needs the
posting to be linked to its transaction.
-}
postedOn :: Hledger.Transaction -> Hledger.Posting -> Day
postedOn transaction posting = fromMaybe transaction.tdate posting.pdate

{- | Whether any posting has a date other than its transaction's. Few transactions
do. In all others every posting is dated by the transaction, so nothing needs to look
at the postings one by one.
-}
hasOwnPostingDates :: Snapshot -> Hledger.Transaction -> Bool
hasOwnPostingDates snapshot transaction =
    transaction.tindex `Set.member` snapshot.ownPostingDates

-- | Every day on which one of these transactions has a posting.
postingDays :: Snapshot -> [Hledger.Transaction] -> Set Day
postingDays snapshot transactions = Set.fromList (concatMap days transactions)
  where
    days transaction
        | hasOwnPostingDates snapshot transaction =
            fmap (postedOn transaction) transaction.tpostings
        | otherwise = [transaction.tdate | not (null transaction.tpostings)]

accountTreeFrom :: [Hledger.Transaction] -> Hledger.Account Hledger.BalanceData
accountTreeFrom transactions =
    HledgerAccount.accountFromPostings
        (\posting -> posting.pdate <|> (Hledger.tdate <$> posting.ptransaction))
        (concatMap (.tpostings) transactions)

{- | The one answer to what kind of account this is: its declared type, else the
nearest declared parent's, else what hledger infers from the name.
-}
accountTypeOf :: Snapshot -> Hledger.AccountName -> Maybe Hledger.AccountType
accountTypeOf snapshot name =
    Map.lookup name snapshot.accountTypes
        <|> HledgerJournal.journalAccountType snapshot.journal name

{- | Read these accounts as booked gains, as if the journal declared them so. The
settings may name accounts that the journal does not tell apart from other income.
-}
withGainAccounts :: (Hledger.AccountName -> Bool) -> Snapshot -> Snapshot
withGainAccounts booksGain snapshot =
    snapshot{accountTypes = Map.mapWithKey gainType snapshot.accountTypes}
  where
    gainType account declared
        | booksGain account = Hledger.Gain
        | otherwise = declared

{- | Whether a commodity is money rather than something owned. The journal's own
use decides; the table of known currencies only settles commodities that are
never priced, because a security's ticker can equal a currency code.
-}
isCurrency :: Snapshot -> Hledger.CommoditySymbol -> Bool
isCurrency snapshot commodity =
    commodity `Map.member` snapshot.moneySince
        || (commodity `Map.notMember` snapshot.pricedSince && isKnownCurrency)
  where
    isKnownCurrency =
        isCurrencyCode commodity
            || isJust (HledgerCurrency.currencyCodeToSymbol commodity)
            || isJust (HledgerCurrency.currencySymbolToCode commodity)

instance Show Snapshot where
    show snapshot = "Snapshot{revision=" <> show snapshot.revision <> "}"
