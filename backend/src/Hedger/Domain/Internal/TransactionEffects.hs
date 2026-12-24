{- | What a transaction does, read from its postings' resolved account types and
signs. Both the main label and the activity events derive from this, so they
cannot disagree.
-}
module Hedger.Domain.Internal.TransactionEffects (
    Leg (..),
    FlowDirection (..),
    Effect (..),
    ActivityIssue (..),
    TransactionEffects (..),
    transactionEffects,
    isOpening,
) where

import Data.Char qualified as Char
import Data.Decimal (Decimal)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day)

import Hledger.Data.Amount qualified as HledgerAmount
import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.Snapshot (Snapshot, accountTypeOf, isCurrency)

-- | One side of a posting. A posting with amounts of both signs yields two legs.
data Leg = Leg
    { account :: Text
    , accountType :: Maybe Hledger.AccountType
    , amount :: Hledger.MixedAmount
    , date :: Day
    }

data FlowDirection = Normal | Reversal
    deriving stock (Eq, Show)

data Effect
    = HoldingAcquired Leg
    | HoldingDisposed Leg
    | HoldingGivenAway Leg
    | HoldingTransferred Leg Leg
    | CashTransferred Leg Leg
    | DebtBorrowed Leg
    | DebtRepaid Leg
    | DebtRefinanced Leg Leg
    | DebtForgiven Leg
    | DebtBorrowingReversed Leg
    | IncomeFlow FlowDirection Leg
    | ExpenseFlow FlowDirection Leg

data ActivityIssue
    = AmbiguousAssetMovement
    | AmbiguousLiabilityMovement
    | UnsupportedAssetMovement
    | UnsupportedLiabilityMovement
    deriving stock (Eq, Ord, Show)

data TransactionEffects = TransactionEffects
    { effects :: [Effect]
    , issues :: Set ActivityIssue
    , debits :: [Leg]
    , credits :: [Leg]
    }

transactionEffects :: Snapshot -> Hledger.Transaction -> TransactionEffects
transactionEffects snapshot transaction
    | isOpening snapshot transaction =
        TransactionEffects{effects = [], issues = Set.empty, debits, credits}
    | otherwise =
        TransactionEffects
            { effects = flows <> assetEffects <> debtEffects
            , issues = assetIssues <> debtIssues
            , debits
            , credits
            }
  where
    (debits, credits) = legsOf snapshot transaction
    ofType types = filter (maybe False (`elem` types) . (.accountType))
    holdingsIn = ofType [Hledger.Asset] debits
    holdingsOut = ofType [Hledger.Asset] credits
    cashIn = ofType [Hledger.Cash] debits
    cashOut = ofType [Hledger.Cash] credits
    debtIn = ofType [Hledger.Liability] credits
    debtOut = ofType [Hledger.Liability] debits
    incomeIn = ofType incomeTypes credits
    expensesIn = ofType [Hledger.Expense] debits
    expensesOut = ofType [Hledger.Expense] credits
    incomeTypes = [Hledger.Revenue, Hledger.Gain]
    flows =
        fmap (IncomeFlow Normal) incomeIn
            <> fmap (IncomeFlow Reversal) (ofType incomeTypes debits)
            <> fmap (ExpenseFlow Normal) expensesIn
            <> fmap (ExpenseFlow Reversal) expensesOut
    (assetEffects, assetIssues)
        | isGivenAway snapshot holdingsIn holdingsOut (expensesIn <> expensesOut) =
            recognised (fmap HoldingGivenAway holdingsOut)
        | otherwise =
            case (mergeByAccount holdingsIn, mergeByAccount holdingsOut) of
                ([], []) -> cashEffects
                ([incoming], [outgoing])
                    | incoming.account /= outgoing.account ->
                        recognised $
                            if isTraded && not (cancels outgoing incoming)
                                then
                                    fmap HoldingAcquired holdingsIn
                                        <> fmap HoldingDisposed holdingsOut
                                else [HoldingTransferred outgoing incoming]
                (incoming, [])
                    | any present [cashOut, debtIn] ->
                        recognised (fmap HoldingAcquired holdingsIn)
                    | otherwise -> uncounted incoming
                ([], outgoing)
                    | any present [cashIn, debtOut] ->
                        recognised (fmap HoldingDisposed holdingsOut)
                    | otherwise -> uncounted outgoing
                _ -> unrecognised AmbiguousAssetMovement
    isTraded = any present [cashIn, cashOut, debtIn, debtOut]
    cancels one other =
        all (== 0) (quantitiesByCommodity [one, other])
    cashEffects =
        case (mergeByAccount cashIn, mergeByAccount cashOut) of
            ([incoming], [outgoing])
                | incoming.account == outgoing.account -> unrecognised AmbiguousAssetMovement
                | present incomeIn -> recognised []
                | otherwise -> recognised [CashTransferred outgoing incoming]
            (incoming, outgoing)
                | length incoming + length outgoing <= 1 -> recognised []
                | otherwise -> unrecognised AmbiguousAssetMovement
    uncounted holdings =
        unrecognised $
            if length holdings == 1
                then UnsupportedAssetMovement
                else AmbiguousAssetMovement
    (debtEffects, debtIssues) =
        case (mergeByAccount debtOut, mergeByAccount debtIn) of
            ([repaid], [borrowed])
                | repaid.account /= borrowed.account ->
                    recognised [DebtRefinanced repaid borrowed]
            ([], _) -> recognised (fmap DebtBorrowed debtIn)
            (_, [])
                | any present [cashOut, holdingsOut] -> recognised (fmap DebtRepaid debtOut)
                -- Withheld from what was earned, not waived by the lender.
                | present cashIn && present incomeIn -> recognised (fmap DebtRepaid debtOut)
                | present incomeIn -> recognised (fmap DebtForgiven debtOut)
                | present expensesOut -> recognised (fmap DebtBorrowingReversed debtOut)
                | otherwise -> unrecognised UnsupportedLiabilityMovement
            _ -> unrecognised AmbiguousLiabilityMovement
    present = not . null
    recognised found = (found, Set.empty)
    unrecognised issue = ([], Set.singleton issue)

-- | The debit and credit legs. Conversion postings only balance the others.
legsOf :: Snapshot -> Hledger.Transaction -> ([Leg], [Leg])
legsOf snapshot transaction = (legsWhere (> 0), legsWhere (< 0))
  where
    postings =
        [ (posting, accountType)
        | posting <- transaction.tpostings
        , let accountType = accountTypeOf snapshot posting.paccount
        , accountType /= Just Hledger.Conversion
        ]
    legsWhere onSide = mapMaybe (legFrom onSide) postings
    legFrom onSide (posting, accountType) =
        case filter (onSide . (.aquantity)) (HledgerAmount.amountsRaw posting.pamount) of
            [] -> Nothing
            amounts ->
                Just
                    Leg
                        { account = posting.paccount
                        , accountType
                        , amount = HledgerAmount.mixed amounts
                        , date = fromMaybe transaction.tdate posting.pdate
                        }

-- | One leg per account, in posting order and dated by its first leg.
mergeByAccount :: [Leg] -> [Leg]
mergeByAccount legs =
    catMaybes
        [ Map.lookup account merged
        | account <- distinct (fmap (.account) legs)
        ]
  where
    merged = Map.fromListWith (flip combine) [(leg.account, leg) | leg <- legs]
    combine first second =
        first{amount = first.amount `HledgerAmount.maPlus` second.amount}
    distinct = go Set.empty
    go _ [] = []
    go seen (name : rest)
        | name `Set.member` seen = go seen rest
        | otherwise = name : go (Set.insert name seen) rest

{- | Whether every unit leaving these holdings is itself expensed, as in a
donation or write-off. Currency is excluded because depreciation has the same
shape, yet the holding is still owned.
-}
isGivenAway :: Snapshot -> [Leg] -> [Leg] -> [Leg] -> Bool
isGivenAway snapshot incoming outgoing expenses =
    null incoming
        && not (null outgoing)
        && all expensedInKind (Map.toList (quantitiesByCommodity outgoing))
  where
    expensed = quantitiesByCommodity expenses
    expensedInKind (commodity, quantity) =
        not (isCurrency snapshot commodity)
            && Map.lookup commodity expensed == Just (negate quantity)

quantitiesByCommodity :: [Leg] -> Map Text Decimal
quantitiesByCommodity legs =
    Map.fromListWith
        (+)
        [ (amount.acommodity, amount.aquantity)
        | leg <- legs
        , amount <- HledgerAmount.amountsRaw leg.amount
        ]

{- | An entry that opens or closes the books. Only an equity account's name can
tell it from any other equity movement.
-}
isOpening :: Snapshot -> Hledger.Transaction -> Bool
isOpening snapshot transaction =
    length accounts > 1
        && any (\(name, kind) -> kind == Just Hledger.Equity && marksOpening name) accounts
        && not (any ((`elem` fmap Just flowTypes) . snd) accounts)
  where
    accounts =
        [ (posting.paccount, kind)
        | posting <- transaction.tpostings
        , let kind = accountTypeOf snapshot posting.paccount
        , kind /= Just Hledger.Conversion
        ]
    flowTypes = [Hledger.Revenue, Hledger.Gain, Hledger.Expense]
    marksOpening = any isMarker . Text.split (== ':') . Text.toLower

{- | One component of an account name that says "opening balances 2024" or
"opening/closing balances", with or without the balances, the number or the
separators. Anything more, as in "house closing costs", names some other equity.
-}
isMarker :: Text -> Bool
isMarker = all (isMarkerWord . withoutNumber) . Text.split (== '/')
  where
    withoutNumber =
        Text.dropWhileEnd Char.isDigit . Text.filter (not . isSeparator)
    isSeparator char = Char.isSpace char || char `elem` ['-', '_']
    isMarkerWord word =
        any (`elem` markers) (word : mapMaybe (`Text.stripSuffix` word) ["balances", "balance"])
    markers = ["opening", "closing", "initial", "starting", "migration"]
