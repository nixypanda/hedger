module Hedger.Domain.Internal.Transaction (
    -- * Types
    TransactionClassification (..),

    -- * Core API
    newestFirst,

    -- * Domain queries
    classificationFor,
    isOpening,
) where

import Data.List qualified as List
import Data.Ord (Down (Down))

import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.Internal.TransactionEffects (
    Effect (..),
    FlowDirection (..),
    Leg (..),
    TransactionEffects (..),
    isOpening,
    transactionEffects,
 )
import Hedger.Domain.Snapshot (Snapshot)

data TransactionClassification
    = OpeningBalance
    | Borrowing
    | Repayment
    | AssetAcquisition
    | AssetDisposal
    | AssetReallocation
    | TransactionIncome
    | TransactionExpense
    | TransactionTransfer
    | Unclassified
    deriving stock (Eq, Show)

newestFirst :: [Hledger.Transaction] -> [Hledger.Transaction]
newestFirst = List.sortOn (\transaction -> (Down transaction.tdate, Down transaction.tindex))

{- | The most telling of a transaction's effects. Amounts are never compared:
quantities of different commodities have no common scale.
-}
classificationFor :: Snapshot -> Hledger.Transaction -> TransactionClassification
classificationFor snapshot transaction
    | isOpening snapshot transaction = OpeningBalance
    | closesFlows = TransactionTransfer
    | otherwise =
        case List.sortOn fst (fmap ranked found.effects) of
            (_, classification) : _ -> classification
            []
                | not (null legs)
                , all (hasAnyType [Hledger.Cash, Hledger.Equity]) legs ->
                    TransactionTransfer
            [] -> Unclassified
  where
    found = transactionEffects snapshot transaction
    legs = found.debits <> found.credits
    cashIn = any (hasAnyType [Hledger.Cash]) found.debits
    cashOut = any (hasAnyType [Hledger.Cash]) found.credits
    debtUp = any (hasAnyType [Hledger.Liability]) found.credits
    debtDown = any (hasAnyType [Hledger.Liability]) found.debits
    earnsIncome = not (null [() | IncomeFlow Normal _ <- found.effects])
    incursExpense = not (null [() | ExpenseFlow Normal _ <- found.effects])
    -- Moving a year's income and expenses into equity earns and spends nothing.
    closesFlows =
        any (hasAnyType [Hledger.Equity]) legs
            && all (hasAnyType (Hledger.Equity : flowTypes)) legs
    flowTypes = [Hledger.Revenue, Hledger.Gain, Hledger.Expense]
    -- With a holding in and another out, paying nothing on top makes it a sale.
    sellsHoldings = (cashIn || debtDown) && not cashOut
    -- A loan paid out in cash is the point of the transaction; otherwise it
    -- only funds whatever else happened.
    loanPaysOut = cashIn && not earnsIncome
    -- Income that lowers the price of a purchase is a discount.
    paysForExpense = incursExpense && (cashOut || debtUp) && not cashIn
    ranked :: Effect -> (Int, TransactionClassification)
    ranked = \case
        HoldingAcquired _ -> (2, AssetAcquisition)
        HoldingDisposed _ -> (if sellsHoldings then 1 else 3, AssetDisposal)
        HoldingTransferred _ _ -> (4, AssetReallocation)
        CashTransferred _ _ -> (4, TransactionTransfer)
        DebtRefinanced _ _ -> (5, TransactionTransfer)
        DebtBorrowed _ -> (if loanPaysOut then 6 else 13, Borrowing)
        -- A repayment withheld from a salary is only where part of it went.
        DebtRepaid _ -> (if cashIn && earnsIncome then 12 else 7, Repayment)
        DebtForgiven _ -> (8, Repayment)
        IncomeFlow _ _ -> (if paysForExpense then 11 else 9, TransactionIncome)
        ExpenseFlow _ _ -> (10, TransactionExpense)
        -- The expense says what a gift was for; the holding is only its means.
        HoldingGivenAway _ -> (10, TransactionExpense)
        DebtBorrowingReversed _ -> (14, Repayment)

hasAnyType :: [Hledger.AccountType] -> Leg -> Bool
hasAnyType types leg = maybe False (`elem` types) leg.accountType
