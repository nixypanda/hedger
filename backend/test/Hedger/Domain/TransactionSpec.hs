module Hedger.Domain.TransactionSpec (
    transactionSpec,
) where

import Control.Monad (when)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (fromGregorian)
import Hedgehog (Gen, Property, PropertyT, assert, footnote, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, testCase)
import Test.Tasty.Hedgehog (testProperty)

import Hledger.Data.Amount (amountsRaw, mixed, num)
import Hledger.Data.Posting (nullposting)
import Hledger.Data.Transaction (nulltransaction)
import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.Snapshot (accountTypeOf)
import Hedger.Domain.Transaction (
    TransactionClassification (..),
    classificationFor,
    isOpening,
    newestFirst,
 )
import Hedger.Generators (
    Intent (..),
    genAccountComponent,
    genIntentTransaction,
    genTransactions,
 )
import Hedger.SyntheticTransactions (mkSnapshot)

transactionSpec :: TestTree
transactionSpec =
    testGroup
        "transaction projection"
        [ testCase
            "orders newest dates first and reverses journal order within a date"
            ordersNewestFirst
        , testProperty "result is sorted in descending order by (date, index)" sortedProperty
        , testGroup
            "classification laws"
            [ testProperty "intent round-trip" intentRoundTrip
            , testProperty "structural postconditions" classificationStructuralPostconditions
            , testProperty "posting order independence" postingOrderIndependence
            ]
        , testGroup
            "isOpening"
            [ testCase "income account disqualifies" openingIncomeDisqualifies
            , testCase "empty debits is not opening" openingEmptyDebits
            ]
        ]

-- Test transactions
incomeTransaction :: Hledger.Transaction
incomeTransaction =
    nulltransaction
        { Hledger.tpostings =
            [ nullposting{Hledger.paccount = "income:salary", Hledger.pamount = mixed [num (-500)]}
            , nullposting{Hledger.paccount = "assets:checking", Hledger.pamount = mixed [num 500]}
            ]
        }

-- isOpening tests
openingIncomeDisqualifies :: Assertion
openingIncomeDisqualifies =
    assertEqual
        "income disqualifies"
        False
        (isOpening (mkSnapshot []) incomeTransaction)

openingEmptyDebits :: Assertion
openingEmptyDebits = do
    let txn =
            nulltransaction
                { Hledger.tpostings =
                    [ nullposting
                        { Hledger.paccount = "equity:opening"
                        , Hledger.pamount = mixed [num (-100)]
                        }
                    ]
                }
    assertEqual "empty debits" False (isOpening (mkSnapshot []) txn)

-- Sorting tests
syntheticTransactions :: [Hledger.Transaction]
syntheticTransactions =
    [ nulltransaction
        { Hledger.tindex = 1
        , Hledger.tdate = fromGregorian 2024 1 1
        , Hledger.tdescription = "Transaction A"
        , Hledger.tpostings = [nullposting]
        }
    , nulltransaction
        { Hledger.tindex = 2
        , Hledger.tdate = fromGregorian 2024 1 2
        , Hledger.tdescription = "Transaction B"
        , Hledger.tpostings = [nullposting]
        }
    , nulltransaction
        { Hledger.tindex = 3
        , Hledger.tdate = fromGregorian 2024 1 3
        , Hledger.tdescription = "Transaction C"
        , Hledger.tpostings = [nullposting]
        }
    , nulltransaction
        { Hledger.tindex = 4
        , Hledger.tdate = fromGregorian 2024 1 4
        , Hledger.tdescription = "Transaction D"
        , Hledger.tpostings = [nullposting]
        }
    , nulltransaction
        { Hledger.tindex = 5
        , Hledger.tdate = fromGregorian 2024 1 5
        , Hledger.tdescription = "Transaction E"
        , Hledger.tpostings = [nullposting]
        }
    ]

ordersNewestFirst :: Assertion
ordersNewestFirst = do
    let sameDate =
            zipWith
                (\index t -> t{Hledger.tdate = fromGregorian 2024 1 1, Hledger.tindex = index})
                [1 ..]
                (take 3 syntheticTransactions)
        sourceIndexes = (.tindex) <$> sameDate
        orderedIndexes = (.tindex) <$> newestFirst sameDate
    assertEqual "" (reverse sourceIndexes) orderedIndexes

sortedProperty :: Hedgehog.Property
sortedProperty =
    property $ do
        transactions <- forAll (genTransactions (Range.linear 0 80))
        let result = newestFirst transactions
            keys = (\t -> (t.tdate, t.tindex)) <$> result
        assert (isDescending keys)

-- Internal helpers
isDescending :: (Ord a) => [a] -> Bool
isDescending [] = True
isDescending [_] = True
isDescending (x : y : rest) = x >= y && isDescending (y : rest)

-- | An account name that classifies into one of the known top-level groups.
genGroupAccountName :: Gen Text
genGroupAccountName = do
    segment <- Gen.element ["assets", "liabilities", "expenses", "income", "equity"]
    subs <- Gen.list (Range.linear 0 3) genAccountComponent
    pure (Text.intercalate ":" (segment : subs))

genGroupPosting :: Gen Hledger.Posting
genGroupPosting = do
    account <- genGroupAccountName
    quantity <- Gen.integral (Range.linearFrom 0 (-1000000) 1000000)
    pure
        nullposting
            { Hledger.paccount = account
            , Hledger.pamount = mixed [num (fromInteger quantity)]
            }

genGroupTransaction :: Gen Hledger.Transaction
genGroupTransaction = do
    year <- Gen.integral (Range.linear 1970 2100)
    month <- Gen.integral (Range.linear 1 12)
    dayOfMonth <- Gen.integral (Range.linear 1 28)
    postings <- Gen.list (Range.linear 1 8) genGroupPosting
    pure
        nulltransaction
            { Hledger.tdate = fromGregorian year month dayOfMonth
            , Hledger.tpostings = postings
            }

isCredit :: Hledger.Posting -> Bool
isCredit p = any ((< 0) . (.aquantity)) (amountsRaw p.pamount)

-- classificationFor laws

-- | The classification that each intent's generated transaction must receive.
intentClassification :: Intent -> TransactionClassification
intentClassification intent = case intent of
    ExpenseIntent -> TransactionExpense
    IncomeIntent -> TransactionIncome
    TransferIntent -> TransactionTransfer
    OpeningIntent -> OpeningBalance
    AcquisitionIntent -> AssetAcquisition
    DisposalIntent -> AssetDisposal
    ReallocationIntent -> AssetReallocation
    BorrowingIntent -> Borrowing
    RepaymentIntent -> Repayment

intentRoundTrip :: Property
intentRoundTrip =
    property $ do
        intent <- forAll (Gen.element [minBound .. maxBound])
        tx <- forAll (genIntentTransaction intent)
        classificationFor (mkSnapshot []) tx === intentClassification intent

{- | Exercise both arbitrary group-shaped accounts and the curated per-intent
recipes, so every classification branch is reachable.
-}
genClassificationTransaction :: Gen Hledger.Transaction
genClassificationTransaction =
    Gen.choice
        [ genGroupTransaction
        , genIntentTransaction =<< Gen.element [minBound .. maxBound]
        ]

isDebit :: Hledger.Posting -> Bool
isDebit p = any ((> 0) . (.aquantity)) (amountsRaw p.pamount)

-- | Postings with a negative quantity; mirrors the domain's internal creditsFor.
creditPostings :: Hledger.Transaction -> [Hledger.Posting]
creditPostings = filter isCredit . (.tpostings)

-- | Postings with a positive quantity; mirrors the domain's internal debitsFor.
debitPostings :: Hledger.Transaction -> [Hledger.Posting]
debitPostings tx = filter isDebit tx.tpostings

-- | Does any posting's inferred account satisfy the predicate?
anyPostingAccount :: [Hledger.AccountType] -> [Hledger.Posting] -> Bool
anyPostingAccount types =
    any ((`elem` fmap Just types) . accountTypeOf (mkSnapshot []) . (.paccount))

classificationStructuralPostconditions :: Property
classificationStructuralPostconditions =
    property $ do
        tx <- forAll genClassificationTransaction
        structuralLaws tx

{- | The classification 'classificationFor' returns must satisfy every
structural invariant implied by the branch that produced it.
-}
structuralLaws :: Hledger.Transaction -> PropertyT IO ()
structuralLaws tx = do
    let classification = classificationFor (mkSnapshot []) tx
        credits = creditPostings tx
        debits = debitPostings tx

    footnote "isOpening implies OpeningBalance"
    when (isOpening (mkSnapshot []) tx) (classification === OpeningBalance)

    footnote "AssetAcquisition implies a cash or liability credit and an asset debit"
    when (classification == AssetAcquisition) $ do
        assert (anyPostingAccount [Hledger.Cash, Hledger.Liability] credits)
        assert (anyPostingAccount [Hledger.Asset] debits)

    footnote "AssetDisposal implies an asset credit and a cash or liability debit"
    when (classification == AssetDisposal) $ do
        assert (anyPostingAccount [Hledger.Asset] credits)
        assert (anyPostingAccount [Hledger.Cash, Hledger.Liability] debits)

    footnote "AssetReallocation implies asset credits and asset debits"
    when (classification == AssetReallocation) $ do
        assert (anyPostingAccount [Hledger.Asset] credits)
        assert (anyPostingAccount [Hledger.Asset] debits)

    footnote "Borrowing implies a liability credit"
    when (classification == Borrowing) (assert (anyPostingAccount [Hledger.Liability] credits))

    footnote "Repayment implies a liability debit"
    when (classification == Repayment) (assert (anyPostingAccount [Hledger.Liability] debits))

    footnote "TransactionExpense implies an expense posting"
    when (classification == TransactionExpense) $
        assert (anyPostingAccount [Hledger.Expense] (credits <> debits))

    footnote "TransactionIncome implies a revenue posting"
    when (classification == TransactionIncome) $
        assert (anyPostingAccount [Hledger.Revenue, Hledger.Gain] (credits <> debits))

postingOrderIndependence :: Property
postingOrderIndependence =
    property $ do
        tx <- forAll genGroupTransaction
        shuffled <- forAll (Gen.shuffle tx.tpostings)
        let reordered = tx{Hledger.tpostings = shuffled}
        classificationFor (mkSnapshot []) reordered === classificationFor (mkSnapshot []) tx
