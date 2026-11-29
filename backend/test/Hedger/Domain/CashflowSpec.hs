module Hedger.Domain.CashflowSpec (
    cashflowSpec,
) where

import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (fromGregorian)
import Hedgehog (Gen, Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, testCase)
import Test.Tasty.Hedgehog (testProperty)

import Hledger.Data.Amount (mixed, num)
import Hledger.Data.Journal (nulljournal)
import Hledger.Data.Posting (nullposting)
import Hledger.Data.Transaction (nulltransaction)
import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.Account (DisplayDepth (..))
import Hedger.Domain.Cashflow (
    BreakdownItem (..),
    CashflowFigures (..),
    computeCashflow,
 )
import Hedger.Domain.Period (Granularity (..))
import Hedger.Domain.Snapshot (Snapshot (..), mkSnapshot)
import Hedger.Generators (displayCommodity, genSnapshot)
import Hedger.TestHelpers (sumQuantities)

cashflowSpec :: TestTree
cashflowSpec =
    testGroup
        "cashflow"
        [ testCase "refunds reduce the depth-collapsed expense balance" refundGrouping
        , testCase "refund-only categories retain negative balances" refundSign
        , testCase "income uses credit-normal signs, including reversals" incomeSigns
        , testCase "fully reimbursed categories disappear after grouping" fullyReimbursed
        , testGroup
            "cashflow conservation"
            [ testProperty
                "income breakdown magnitude is invariant under display depth"
                incomeDepthInvariance
            , testProperty
                "expense breakdown magnitude is invariant under display depth"
                expenseDepthInvariance
            ]
        ]

refundGrouping :: Assertion
refundGrouping =
    assertEqual "net expenses, not gross magnitudes" [("expenses:travel", 70)] $
        fmap
            (\item -> (item.account, item.quantity))
            (cashflowFigures reimbursementSnapshot Monthly Depth2).expenseBreakdownItems

refundSign :: Assertion
refundSign =
    assertEqual "refund remains negative" [("expenses:travel:refund", -30)] $
        fmap (\item -> (item.account, item.quantity)) $
            filter
                ((< 0) . (.quantity))
                (cashflowFigures reimbursementSnapshot Monthly Depth3).expenseBreakdownItems

incomeSigns :: Assertion
incomeSigns =
    assertEqual "income and reversal signs" [("income:reversal", -20), ("income:salary", 200)] $
        fmap
            (\item -> (item.account, item.quantity))
            (cashflowFigures reimbursementSnapshot Monthly Depth2).incomeBreakdownItems

fullyReimbursed :: Assertion
fullyReimbursed =
    assertEqual "zero net category omitted" 0 $
        length $
            ( cashflowFigures
                (snapshotWith [("expenses:travel:cost", 30), ("expenses:travel:refund", -30)])
                Monthly
                Depth2
            ).expenseBreakdownItems

reimbursementSnapshot :: Snapshot
reimbursementSnapshot =
    snapshotWith
        [ ("expenses:travel:cost", 100)
        , ("expenses:travel:refund", -30)
        , ("income:salary", -200)
        , ("income:reversal", 20)
        ]

snapshotWith :: [(Text, Integer)] -> Snapshot
snapshotWith entries =
    mkSnapshot
        nulljournal
            { Hledger.jaccounttypes =
                Map.fromList
                    [ ("expenses:travel:cost", Hledger.Expense)
                    , ("expenses:travel:refund", Hledger.Expense)
                    , ("income:salary", Hledger.Revenue)
                    , ("income:reversal", Hledger.Revenue)
                    , ("assets:bank", Hledger.Asset)
                    ]
            , Hledger.jtxns = [transaction]
            }
        "md5:reimbursement"
  where
    transaction =
        nulltransaction
            { Hledger.tdate = fromGregorian 2024 5 24
            , Hledger.tpostings =
                fmap (uncurry posting) (entries <> [("assets:bank", balancingQuantity)])
            }
    balancingQuantity = negate (sum (fmap snd entries))
    posting account quantity =
        nullposting
            { Hledger.paccount = account
            , Hledger.pdate = Just (fromGregorian 2024 5 24)
            , Hledger.pamount = mixed [amount quantity]
            }
    amount quantity = (num (fromInteger quantity)){Hledger.acommodity = displayCommodity}

depths :: [DisplayDepth]
depths = [Depth1, Depth2, Depth3, Depth4]

genGranularity :: Gen Granularity
genGranularity = Gen.element [Monthly, Yearly]

incomeDepthInvariance :: Property
incomeDepthInvariance =
    property $ do
        snapshot <- forAll genSnapshot
        granularity <- forAll genGranularity
        let totalAt depth =
                sumQuantities
                    (cashflowFigures snapshot granularity depth).incomeBreakdownItems
        for_ depths $ \depth ->
            totalAt depth === totalAt Depth1

expenseDepthInvariance :: Property
expenseDepthInvariance =
    property $ do
        snapshot <- forAll genSnapshot
        granularity <- forAll genGranularity
        let totalAt depth =
                sumQuantities
                    (cashflowFigures snapshot granularity depth).expenseBreakdownItems
        for_ depths $ \depth ->
            totalAt depth === totalAt Depth1

cashflowFigures :: Snapshot -> Granularity -> DisplayDepth -> CashflowFigures
cashflowFigures snapshot granularity depth =
    computeCashflow
        snapshot
        snapshot.transactions
        granularity
        displayCommodity
        Nothing
        Nothing
        depth
        depth
