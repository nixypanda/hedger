{- | Posting-level activity classification. A transaction can produce several
effects, and the valued effects carry only accounts from their own group.
-}
module Hedger.Domain.ActivityEvent (
    PositiveAmount,
    positiveAmountValue,
    AssetAccount,
    assetAccountName,
    LiabilityAccount,
    liabilityAccountName,
    IncomeAccount,
    incomeAccountName,
    ExpenseAccount,
    expenseAccountName,
    FlowChange (..),
    AssetMovement (..),
    LiabilityMovement (..),
    ActivityEvent (..),
    ActivityIssue (..),
    EventGroup (..),
    DatedEvent (..),
    classifyTransaction,
    classifyTransactionFor,
    classifyTransactionsFor,
    activityLabelsFor,
) where

import Data.Decimal (Decimal)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (Day)

import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.Account (negligibleIn)
import Hedger.Domain.Internal.TransactionEffects (
    ActivityIssue (..),
    Effect (..),
    FlowDirection (..),
    Leg (..),
    TransactionEffects (..),
    transactionEffects,
 )
import Hedger.Domain.Snapshot (Snapshot)
import Hedger.Domain.Valuation (
    Conversion (..),
    conversionFromMixed,
    conversionMissing,
    conversionValue,
    exchangedValue,
 )

-- * Amounts and accounts

newtype PositiveAmount = PositiveAmount Decimal
    deriving stock (Eq, Show)

positiveAmountValue :: PositiveAmount -> Decimal
positiveAmountValue (PositiveAmount amount) = amount

positiveAmount :: Decimal -> Decimal -> Maybe PositiveAmount
positiveAmount negligible amount
    | amount > 0 && amount >= negligible = Just (PositiveAmount amount)
    | otherwise = Nothing

newtype AssetAccount = AssetAccount Text
    deriving stock (Eq, Show)

assetAccountName :: AssetAccount -> Text
assetAccountName (AssetAccount name) = name

newtype LiabilityAccount = LiabilityAccount Text
    deriving stock (Eq, Show)

liabilityAccountName :: LiabilityAccount -> Text
liabilityAccountName (LiabilityAccount name) = name

newtype IncomeAccount = IncomeAccount Text
    deriving stock (Eq, Show)

incomeAccountName :: IncomeAccount -> Text
incomeAccountName (IncomeAccount name) = name

newtype ExpenseAccount = ExpenseAccount Text
    deriving stock (Eq, Show)

expenseAccountName :: ExpenseAccount -> Text
expenseAccountName (ExpenseAccount name) = name

-- * Events

data FlowChange = Posted PositiveAmount | Reversed PositiveAmount
    deriving stock (Eq, Show)

data AssetMovement
    = Acquired AssetAccount PositiveAmount
    | Disposed AssetAccount PositiveAmount
    | Transferred AssetAccount PositiveAmount AssetAccount PositiveAmount
    deriving stock (Eq, Show)

data LiabilityMovement
    = Borrowed LiabilityAccount PositiveAmount
    | Repaid LiabilityAccount PositiveAmount
    | Refinanced LiabilityAccount PositiveAmount LiabilityAccount PositiveAmount
    | Forgiven LiabilityAccount PositiveAmount
    | BorrowingReversed LiabilityAccount PositiveAmount
    deriving stock (Eq, Show)

data ActivityEvent
    = AssetEvent AssetMovement
    | LiabilityEvent LiabilityMovement
    | IncomeEvent IncomeAccount FlowChange
    | ExpenseEvent ExpenseAccount FlowChange
    deriving stock (Eq, Show)

data EventGroup = AssetGroup | LiabilityGroup | IncomeGroup | ExpenseGroup
    deriving stock (Eq, Show)

-- | An event with the date of the posting it comes from.
data DatedEvent = DatedEvent
    { date :: Day
    , valued :: Conversion ActivityEvent
    }

-- * Classification

classifyTransaction ::
    Snapshot -> Text -> Hledger.Transaction -> ([ActivityEvent], Set Text, Set ActivityIssue)
classifyTransaction = classifyTransactionWith (const True) (const True)

classifyTransactionFor ::
    EventGroup ->
    Snapshot ->
    Text ->
    Hledger.Transaction ->
    ([ActivityEvent], Set Text, Set ActivityIssue)
classifyTransactionFor group = classifyTransactionWith (belongs group) (issueBelongs group)

classifyTransactionWith ::
    (Effect -> Bool) ->
    (ActivityIssue -> Bool) ->
    Snapshot ->
    Text ->
    Hledger.Transaction ->
    ([ActivityEvent], Set Text, Set ActivityIssue)
classifyTransactionWith include includeIssue snapshot commodity transaction =
    ( mapMaybe conversionValue conversions
    , Set.unions (fmap conversionMissing conversions)
    , Set.filter includeIssue found.issues
    )
  where
    found = transactionEffects snapshot transaction
    conversions =
        (.valued) . valueEffect (exchangedValuer snapshot commodity)
            <$> filter include found.effects

{- | Every transaction's events of one group. The transactions share one valuer,
so a report builds hledger's price lookups once.
-}
classifyTransactionsFor ::
    EventGroup ->
    Snapshot ->
    Text ->
    [Hledger.Transaction] ->
    [(Hledger.Transaction, [DatedEvent], Set ActivityIssue)]
classifyTransactionsFor group snapshot commodity = fmap classify
  where
    valuer = exchangedValuer snapshot commodity
    classify transaction =
        let found = transactionEffects snapshot transaction
         in ( transaction
            , valueEffect valuer <$> filter (belongs group) found.effects
            , Set.filter (issueBelongs group) found.issues
            )

belongs :: EventGroup -> Effect -> Bool
belongs group effect =
    group == case effect of
        HoldingAcquired _ -> AssetGroup
        HoldingDisposed _ -> AssetGroup
        HoldingGivenAway _ -> AssetGroup
        HoldingTransferred _ _ -> AssetGroup
        CashTransferred _ _ -> AssetGroup
        DebtBorrowed _ -> LiabilityGroup
        DebtRepaid _ -> LiabilityGroup
        DebtRefinanced _ _ -> LiabilityGroup
        DebtForgiven _ -> LiabilityGroup
        DebtBorrowingReversed _ -> LiabilityGroup
        IncomeFlow _ _ -> IncomeGroup
        ExpenseFlow _ _ -> ExpenseGroup

issueBelongs :: EventGroup -> ActivityIssue -> Bool
issueBelongs group issue =
    group == case issue of
        AmbiguousAssetMovement -> AssetGroup
        UnsupportedAssetMovement -> AssetGroup
        AmbiguousLiabilityMovement -> LiabilityGroup
        UnsupportedLiabilityMovement -> LiabilityGroup

-- * Valuation

type Valuer = Day -> Hledger.MixedAmount -> Conversion PositiveAmount

exchangedValuer :: Snapshot -> Text -> Valuer
exchangedValuer snapshot commodity = \day ->
    positivePart negligible . conversionFromMixed commodity . exchanged day
  where
    negligible = negligibleIn snapshot commodity
    exchanged = exchangedValue snapshot commodity

{- | A missing conversion never emits half of a linked transfer or refinance. A
one-sided event keeps the part that converts, as Cashflow does.
-}
valueEffect :: Valuer -> Effect -> DatedEvent
valueEffect valuer = \case
    HoldingAcquired leg -> single (AssetEvent . Acquired (AssetAccount leg.account)) leg
    HoldingDisposed leg -> disposed leg
    HoldingGivenAway leg -> disposed leg
    HoldingTransferred source destination -> transferred source destination
    CashTransferred source destination -> transferred source destination
    DebtBorrowed leg -> liability Borrowed leg
    DebtRepaid leg -> liability Repaid leg
    DebtRefinanced old new ->
        linked
            ( \repaid borrowed ->
                LiabilityEvent
                    ( Refinanced
                        (LiabilityAccount old.account)
                        repaid
                        (LiabilityAccount new.account)
                        borrowed
                    )
            )
            old
            new
    DebtForgiven leg -> liability Forgiven leg
    DebtBorrowingReversed leg -> liability BorrowingReversed leg
    IncomeFlow direction leg ->
        single (IncomeEvent (IncomeAccount leg.account) . change direction) leg
    ExpenseFlow direction leg ->
        single (ExpenseEvent (ExpenseAccount leg.account) . change direction) leg
  where
    disposed leg = single (AssetEvent . Disposed (AssetAccount leg.account)) leg
    liability movement leg =
        single (LiabilityEvent . movement (LiabilityAccount leg.account)) leg
    transferred source destination =
        linked
            ( \outgoing incoming ->
                AssetEvent
                    ( Transferred
                        (AssetAccount source.account)
                        outgoing
                        (AssetAccount destination.account)
                        incoming
                    )
            )
            source
            destination
    change = \case
        Normal -> Posted
        Reversal -> Reversed
    single event leg =
        DatedEvent
            { date = leg.date
            , valued = event <$> valuer leg.date leg.amount
            }
    linked event source destination =
        DatedEvent
            { date = source.date
            , valued =
                both
                    event
                    (valuer source.date source.amount)
                    (valuer source.date destination.amount)
            }

positivePart :: Decimal -> Conversion Decimal -> Conversion PositiveAmount
positivePart negligible = \case
    Converted amount -> maybe NotApplicable Converted (positive amount)
    PartlyConverted amount missing ->
        maybe (Unconverted missing) (`PartlyConverted` missing) (positive amount)
    Unconverted missing -> Unconverted missing
    NotApplicable -> NotApplicable
  where
    positive = positiveAmount negligible . abs

both :: (left -> right -> result) -> Conversion left -> Conversion right -> Conversion result
both combine left right =
    case NonEmpty.nonEmpty (Set.toList (conversionMissing left <> conversionMissing right)) of
        Just missing -> Unconverted missing
        Nothing ->
            maybe
                NotApplicable
                Converted
                (combine <$> conversionValue left <*> conversionValue right)

-- * Labels

-- | Stable labels for the transaction API; no display conversion is needed.
activityLabelsFor :: Snapshot -> Hledger.Transaction -> [Text]
activityLabelsFor snapshot transaction =
    List.nub (fmap label (transactionEffects snapshot transaction).effects)
  where
    label = \case
        HoldingAcquired _ -> "asset_acquisition"
        HoldingDisposed _ -> "asset_disposal"
        HoldingGivenAway _ -> "asset_disposal"
        HoldingTransferred _ _ -> "asset_transfer"
        CashTransferred _ _ -> "asset_transfer"
        DebtBorrowed _ -> "borrowing"
        DebtRepaid _ -> "repayment"
        DebtRefinanced _ _ -> "refinancing"
        DebtForgiven _ -> "debt_forgiveness"
        DebtBorrowingReversed _ -> "borrowing_reversal"
        IncomeFlow Normal _ -> "income"
        IncomeFlow Reversal _ -> "income_reversal"
        ExpenseFlow Normal _ -> "expense"
        ExpenseFlow Reversal _ -> "expense_reversal"
