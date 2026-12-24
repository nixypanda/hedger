module Hedger.Domain.ActivityEventSpec (
    activityEventSpec,
) where

import Control.Monad (when)
import Data.Decimal (Decimal)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, Property, annotateShow, assert, cover, discard, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, testCase)
import Test.Tasty.Hedgehog (testProperty)

import Hledger.Data.Amount (amountsRaw, mixed, num)
import Hledger.Data.Journal (nulljournal)
import Hledger.Data.Posting (nullposting)
import Hledger.Data.Transaction (nulltransaction)
import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.ActivityEvent (
    ActivityEvent (..),
    ActivityIssue (..),
    AssetMovement (..),
    activityLabelsFor,
    classifyTransaction,
    positiveAmountValue,
 )
import Hedger.Domain.Snapshot (Snapshot, mkSnapshot)
import Hedger.Domain.Transaction (TransactionClassification (..), classificationFor)
import Hedger.Generators (Intent (..), genIntentTransaction)

activityEventSpec :: TestTree
activityEventSpec =
    testGroup
        "transaction effects"
        [ testProperty
            "account names do not matter once types are declared"
            namesDoNotMatter
        , testProperty "a fee never hides the other effects" feeHidesNothing
        , testProperty "splitting a posting changes nothing" splittingChangesNothing
        , testProperty
            "two movements of one kind in one transaction keep that kind"
            mergingKeepsKind
        , testProperty "the unit a holding is counted in does not matter" unitsDoNotMatter
        , testProperty "conversion postings change nothing" conversionPostingsAreNeutral
        , testProperty
            "opening balances are recognised whatever the opening net worth"
            openingWithAnySign
        , testProperty "the main label is one of the effects" labelIsAnEffect
        , testProperty "income and expenses survive a merge" flowsSurviveMerging
        , testProperty "no holding movement is lost" holdingsAreConserved
        , testProperty "the relative size of two movements does not matter" sizeDoesNotMatter
        , testProperty "subaccounts inherit a declared type" subaccountsInherit
        , testProperty
            "a cash transfer alongside a holding movement changes nothing"
            cashTransferIsSecondary
        , testCase
            "a holding that enters and leaves one account is reported as ambiguous"
            sameAccountIsAmbiguous
        , testCase
            "cash into or out of two accounts at once raises no issue"
            cashIntoTwoAccountsIsClear
        , testGroup "opening account names" (fmap openingNameCase openingNames)
        , testGroup "everyday transactions" (fmap everydayCase everydayTransactions)
        ]

data Outcome = Outcome
    { label :: TransactionClassification
    , effects :: Set Text
    }
    deriving stock (Eq, Show)

outcome :: Map Text Hledger.AccountType -> Hledger.Transaction -> Outcome
outcome types transaction =
    Outcome
        { label = classificationFor snapshot transaction
        , effects = Set.fromList (activityLabelsFor snapshot transaction)
        }
  where
    snapshot = snapshotOf types transaction

snapshotOf :: Map Text Hledger.AccountType -> Hledger.Transaction -> Snapshot
snapshotOf types transaction =
    mkSnapshot
        nulljournal{Hledger.jaccounttypes = types, Hledger.jtxns = [transaction]}
        "md5:effects"

data NamedAccount = NamedAccount
    { conventional :: Text
    , opaque :: Text
    , declaredType :: Hledger.AccountType
    }

{- | Every account 'genIntentTransaction' uses, with a second name whose words
suggest a different type. Only the opening equity account keeps its word, since
nothing but its name marks an opening entry.
-}
namedAccounts :: [NamedAccount]
namedAccounts =
    [ NamedAccount "assets:cash:bank" "konto:a" Hledger.Cash
    , NamedAccount "assets:checking" "konto:b" Hledger.Cash
    , NamedAccount "assets:savings" "konto:opening" Hledger.Cash
    , NamedAccount "assets:investments:stock" "besitz:deposit" Hledger.Asset
    , NamedAccount "assets:investments:fund" "besitz:openbank:current" Hledger.Asset
    , NamedAccount "assets:property:home" "besitz:wallet" Hledger.Asset
    , NamedAccount "liabilities:loan:personal" "schuld:initial" Hledger.Liability
    , NamedAccount "liabilities:card" "schuld:cash" Hledger.Liability
    , NamedAccount "income:salary" "ertrag:a" Hledger.Revenue
    , NamedAccount "income:capital:gains" "ertrag:b" Hledger.Revenue
    , NamedAccount "expenses:food" "aufwand:a" Hledger.Expense
    , NamedAccount "expenses:financial:interest" "aufwand:b" Hledger.Expense
    , NamedAccount openingAccount "kapital:opening" Hledger.Equity
    , NamedAccount "equity:balance adjustments" "kapital:abgleich" Hledger.Equity
    , NamedAccount "equity:retained" "kapital:vortrag" Hledger.Equity
    , NamedAccount "equity:conversion" "kapital:tausch" Hledger.Conversion
    ]

openingAccount :: Text
openingAccount = "equity:opening"

conventionalTypes :: Map Text Hledger.AccountType
conventionalTypes =
    Map.fromList [(account.conventional, account.declaredType) | account <- namedAccounts]

genIntent :: Gen Intent
genIntent = Gen.enumBounded

genMovement :: Gen (Intent, Hledger.Transaction)
genMovement = do
    intent <- Gen.filter (/= OpeningIntent) genIntent
    transaction <- genIntentTransaction intent
    pure (intent, transaction)

namesDoNotMatter :: Property
namesDoNotMatter =
    property $ do
        transaction <- forAll (genIntent >>= genIntentTransaction)
        let renamed = withPostings (fmap rename) transaction
        outcome opaqueTypes renamed === outcome conventionalTypes transaction
  where
    names = Map.fromList [(account.conventional, account.opaque) | account <- namedAccounts]
    opaqueTypes =
        Map.fromList [(account.opaque, account.declaredType) | account <- namedAccounts]
    rename posting =
        posting
            { Hledger.paccount =
                fromMaybe posting.paccount (Map.lookup posting.paccount names)
            }

{- | The fee is a tenth of the amount and comes out of the cash already moving,
or out of a separate cash account when none does.
-}
feeHidesNothing :: Property
feeHidesNothing =
    property $ do
        (intent, transaction) <- forAll genMovement
        let before = outcome conventionalTypes transaction
            after = outcome conventionalTypes (withPostings addFee transaction)
        annotateShow (intent, before, after)
        after.label === before.label
        assert (before.effects `Set.isSubsetOf` after.effects)

addFee :: [Hledger.Posting] -> [Hledger.Posting]
addFee postings =
    usd "expenses:financial:interest" fee : case List.partition payer postings of
        (paying : others, rest) -> plus (negate fee) paying : (others <> rest)
        ([], rest) -> usd "assets:cash:bank" (negate fee) : rest
  where
    fee = maximum (fmap (abs . quantityOf) postings) / 10
    credits = filter ((< 0) . quantityOf) (filter isCashPosting postings)
    payer posting =
        isCashPosting posting && (null credits || quantityOf posting < 0)
    isCashPosting posting =
        Map.lookup posting.paccount conventionalTypes == Just Hledger.Cash

splittingChangesNothing :: Property
splittingChangesNothing =
    property $ do
        transaction <- forAll (genIntent >>= genIntentTransaction)
        position <-
            forAll (Gen.integral (Range.constant 0 (length transaction.tpostings - 1)))
        let split posting = [halve posting, halve posting]
            postings = zip [0 ..] transaction.tpostings
            splitPostings =
                concat [if index == position then split p else [p] | (index, p) <- postings]
        outcome conventionalTypes (withPostings (const splitPostings) transaction)
            === outcome conventionalTypes transaction
  where
    halve posting = usd posting.paccount (quantityOf posting / 2)

mergingKeepsKind :: Property
mergingKeepsKind =
    property $ do
        intent <-
            forAll . Gen.element $
                [ AcquisitionIntent
                , DisposalIntent
                , BorrowingIntent
                , RepaymentIntent
                , IncomeIntent
                , ExpenseIntent
                ]
        first <- forAll (genIntentTransaction intent)
        second <- forAll (genIntentTransaction intent)
        cover 20 "different accounts" (accountsOf first /= accountsOf second)
        outcome conventionalTypes (merge first second) === outcome conventionalTypes first
  where
    accountsOf transaction = Set.fromList (fmap (.paccount) transaction.tpostings)

-- | Buying a holding for the same money, counted in more or fewer units.
unitsDoNotMatter :: Property
unitsDoNotMatter =
    property $ do
        cost <- forAll (fromInteger <$> Gen.integral (Range.linear 100 100000))
        fee <- forAll (fromInteger <$> Gen.integral (Range.linear 1 50))
        let purchase units =
                withPostings
                    ( const
                        [ holding units cost
                        , usd "expenses:financial:interest" fee
                        , usd "assets:cash:bank" (negate (cost + fee))
                        ]
                    )
                    nulltransaction
        units <- forAll (Gen.element [0.001, 0.5, 1, 3, 1000, 1000000])
        outcome conventionalTypes (purchase units) === outcome conventionalTypes (purchase cost)
  where
    holding units cost =
        nullposting
            { Hledger.paccount = "assets:investments:stock"
            , Hledger.pamount =
                mixed
                    [ (num units)
                        { Hledger.acommodity = "STK"
                        , Hledger.acost = Just (Hledger.TotalCost (dollars cost))
                        }
                    ]
            }

conversionPostingsAreNeutral :: Property
conversionPostingsAreNeutral =
    property $ do
        transaction <- forAll (genIntent >>= genIntentTransaction)
        quantity <- forAll (fromInteger <$> Gen.integral (Range.linear 1 1000000))
        let conversion =
                [usd "equity:conversion" quantity, usd "equity:conversion" (negate quantity)]
        outcome conventionalTypes (withPostings (<> conversion) transaction)
            === outcome conventionalTypes transaction

openingWithAnySign :: Property
openingWithAnySign =
    property $ do
        balances <- forAll (Gen.list (Range.linear 1 6) genBalance)
        let net = sum (fmap snd balances)
            opening =
                withPostings
                    (const (usd openingAccount (negate net) : fmap (uncurry usd) balances))
                    nulltransaction
        cover 20 "opens with more debt than assets" (net < 0)
        outcome conventionalTypes opening
            === Outcome{label = OpeningBalance, effects = Set.empty}
  where
    genBalance = do
        quantity <- fromInteger <$> Gen.integral (Range.linear 1 100000)
        Gen.element
            [ ("assets:cash:bank", quantity)
            , ("assets:investments:stock", quantity)
            , ("liabilities:loan:personal", negate quantity)
            , ("liabilities:card", negate quantity)
            ]

labelIsAnEffect :: Property
labelIsAnEffect =
    property $ do
        (_, first) <- forAll genMovement
        (_, second) <- forAll genMovement
        let result = outcome conventionalTypes (merge first second)
        annotateShow result
        cover 30 "several effects" (Set.size result.effects > 1)
        assert $
            if Set.null result.effects
                then result.label `elem` [Unclassified, TransactionTransfer]
                else any (`Set.member` result.effects) (effectsNamed result.label)

flowsSurviveMerging :: Property
flowsSurviveMerging =
    property $ do
        (_, first) <- forAll genMovement
        (_, second) <- forAll genMovement
        flowsOf (merge first second) === flowsOf first <> flowsOf second
  where
    flowsOf transaction =
        Set.intersection
            (Set.fromList ["income", "expense"])
            (outcome conventionalTypes transaction).effects

sizeDoesNotMatter :: Property
sizeDoesNotMatter =
    property $ do
        (_, first) <- forAll genMovement
        (_, second) <- forAll genMovement
        factor <- forAll (Gen.element [0.01, 0.1, 10, 1000])
        let scaled = withPostings (fmap (scale factor)) second
        -- Holdings that cancel out are a transfer, which no other size can be.
        when
            (holdingsCancel (merge first scaled) /= holdingsCancel (merge first second))
            discard
        outcome conventionalTypes (merge first scaled)
            === outcome conventionalTypes (merge first second)
  where
    scale factor posting = usd posting.paccount (factor * quantityOf posting)
    holdingsCancel transaction =
        sum (fmap quantityOf (filter isHoldingPosting transaction.tpostings)) == 0

isHoldingPosting :: Hledger.Posting -> Bool
isHoldingPosting posting =
    Map.lookup posting.paccount conventionalTypes == Just Hledger.Asset

{- | A transfer only moves value between holdings. Once cash or debt moves too,
whatever the holdings gained or lost has to show up as acquired or disposed of,
unless the movement is reported as unexplained.
-}
holdingsAreConserved :: Property
holdingsAreConserved =
    property $ do
        first <- forAll genHoldingMovement
        second <- forAll genHoldingMovement
        let transaction = merge first second
            (events, _, issues) =
                classifyTransaction (snapshotOf conventionalTypes transaction) "USD" transaction
            net = sum (fmap quantityOf (filter isHoldingPosting transaction.tpostings))
        annotateShow events
        when (Set.disjoint issues assetIssues && any isFundingPosting transaction.tpostings) $ do
            cover 10 "one holding exchanged for another" $
                length (accountsWhere (> 0) transaction) == 1
                    && length (accountsWhere (< 0) transaction) == 1
                    && net /= 0
            sum (fmap holdingChange events) === net
  where
    assetIssues = Set.fromList [AmbiguousAssetMovement, UnsupportedAssetMovement]
    genHoldingMovement =
        Gen.element [AcquisitionIntent, DisposalIntent, ReallocationIntent]
            >>= genIntentTransaction
    accountsWhere sign transaction =
        List.nub
            [ posting.paccount
            | posting <- transaction.tpostings
            , isHoldingPosting posting
            , sign (quantityOf posting)
            ]
    isFundingPosting posting =
        Map.lookup posting.paccount conventionalTypes
            `elem` [Just Hledger.Cash, Just Hledger.Liability]
    holdingChange event =
        case event of
            AssetEvent (Acquired _ gained) -> positiveAmountValue gained
            AssetEvent (Disposed _ lost) -> negate (positiveAmountValue lost)
            _ -> 0

openingNames :: [(Text, Bool)]
openingNames =
    [ ("equity:opening", True)
    , ("equity:opening balances", True)
    , ("equity:openingbalance2023", True)
    , ("equity:opening balances 2024", True)
    , ("equity:closing balances", True)
    , ("equity:opening:2024", True)
    , ("equity:opening/closing balances", True)
    , ("equity:starting balances", True)
    , ("equity:migration", True)
    , ("equity:house closing costs", False)
    , ("equity:initial capital", False)
    , ("equity:grand opening fund", False)
    , ("equity:reopening", False)
    ]

openingNameCase :: (Text, Bool) -> TestTree
openingNameCase (name, opens) =
    testCase (Text.unpack name) $
        assertEqual "is an opening balance" opens (label == OpeningBalance)
  where
    Outcome{label} =
        outcome
            (Map.insert name Hledger.Equity conventionalTypes)
            (withPostings (const [usd "assets:cash:bank" 100, usd name (-100)]) nulltransaction)

subaccountsInherit :: Property
subaccountsInherit =
    property $ do
        transaction <- forAll (genIntent >>= genIntentTransaction)
        let child posting =
                posting{Hledger.paccount = posting.paccount <> ":konto"}
        outcome conventionalTypes (withPostings (fmap child) transaction)
            === outcome conventionalTypes transaction

cashTransferIsSecondary :: Property
cashTransferIsSecondary =
    property $ do
        intent <-
            forAll (Gen.element [AcquisitionIntent, DisposalIntent, ReallocationIntent])
        movement <- forAll (genIntentTransaction intent)
        transfer <- forAll (genIntentTransaction TransferIntent)
        outcome conventionalTypes (merge movement transfer)
            === outcome conventionalTypes movement

-- | Cash that all comes from outside, or all goes there, has nothing to be paired with.
cashIntoTwoAccountsIsClear :: Assertion
cashIntoTwoAccountsIsClear =
    assertEqual "issues" [Set.empty, Set.empty] (issuesOf <$> [salary, rent])
  where
    issuesOf transaction =
        let (_, _, issues) =
                classifyTransaction
                    (snapshotOf conventionalTypes transaction)
                    "USD"
                    transaction
         in issues
    salary = twoAccounts "income:salary" 1
    rent = twoAccounts "expenses:rent" (-1)
    twoAccounts other direction =
        withPostings
            ( const
                [ usd "assets:cash:bank" (60 * direction)
                , usd "assets:cash:wallet" (40 * direction)
                , usd other (-100 * direction)
                ]
            )
            nulltransaction

sameAccountIsAmbiguous :: Assertion
sameAccountIsAmbiguous =
    assertEqual "events and issues" ([], Set.singleton AmbiguousAssetMovement) (events, issues)
  where
    (events, _, issues) =
        classifyTransaction (snapshotOf conventionalTypes split) "USD" split
    split =
        withPostings
            ( const
                [ usd "assets:investments:stock" (-10)
                , usd "assets:investments:stock" 20
                , usd "equity:balance adjustments" (-10)
                ]
            )
            nulltransaction

data Everyday = Everyday
    { name :: String
    , movements :: [(Text, Decimal, Text)]
    , expected :: Outcome
    }

everydayCase :: Everyday -> TestTree
everydayCase everyday =
    testCase everyday.name $
        assertEqual "label and effects" everyday.expected $
            outcome conventionalTypes (withPostings (const postings) nulltransaction)
  where
    postings =
        [ nullposting
            { Hledger.paccount = account
            , Hledger.pamount = mixed [(num quantity){Hledger.acommodity = commodity}]
            }
        | (account, quantity, commodity) <- everyday.movements
        ]

outcomeOf :: TransactionClassification -> [Text] -> Outcome
outcomeOf label effects = Outcome{label, effects = Set.fromList effects}

everydayTransactions :: [Everyday]
everydayTransactions =
    [ Everyday
        "mortgage payment with interest is a repayment"
        [(loan, 800, "USD"), (interest, 200, "USD"), (bank, -1000, "USD")]
        (outcomeOf Repayment ["expense", "repayment"])
    , Everyday
        "home bought with a mortgage is an acquisition"
        [(home, 500, "USD"), (bank, -100, "USD"), (loan, -400, "USD")]
        (outcomeOf AssetAcquisition ["asset_acquisition", "borrowing"])
    , Everyday
        "sale proceeds that pay off a loan are a disposal"
        [(home, -400, "USD"), (loan, 400, "USD")]
        (outcomeOf AssetDisposal ["asset_disposal", "repayment"])
    , Everyday
        "credit card purchase is an expense"
        [("expenses:food", 50, "USD"), (card, -50, "USD")]
        (outcomeOf TransactionExpense ["borrowing", "expense"])
    , Everyday
        "credit card refund is an expense"
        [(card, 50, "USD"), ("expenses:food", -50, "USD")]
        (outcomeOf TransactionExpense ["borrowing_reversal", "expense_reversal"])
    , Everyday
        "interest added to a loan is an expense"
        [(interest, 50, "USD"), (loan, -50, "USD")]
        (outcomeOf TransactionExpense ["borrowing", "expense"])
    , Everyday
        "salary with tax withheld is income"
        [(bank, 700, "USD"), (interest, 300, "USD"), (salary, -1000, "USD")]
        (outcomeOf TransactionIncome ["expense", "income"])
    , Everyday
        "salary in one account and spending from another is income"
        [ (bank, 100, "USD")
        , (salary, -100, "USD")
        , ("assets:savings", -20, "USD")
        , ("expenses:food", 20, "USD")
        ]
        (outcomeOf TransactionIncome ["expense", "income"])
    , Everyday
        "shares vested and partly sold for tax are income"
        [ (stock, 100, "AAPL")
        , (stock, -30, "AAPL")
        , (interest, 3000, "USD")
        , (salary, -10000, "USD")
        ]
        (outcomeOf TransactionIncome ["expense", "income"])
    , Everyday
        "trading a holding in for a dearer one is an acquisition"
        [(home, 1000, "USD"), (stock, -400, "USD"), (bank, -600, "USD")]
        (outcomeOf AssetAcquisition ["asset_acquisition", "asset_disposal"])
    , Everyday
        "trading a holding in for a cheaper one is a disposal"
        [(home, 60, "USD"), (bank, 40, "USD"), (stock, -100, "USD")]
        (outcomeOf AssetDisposal ["asset_acquisition", "asset_disposal"])
    , Everyday
        "trading a holding in with a loan is an acquisition"
        [(home, 500, "USD"), (stock, -400, "USD"), (loan, -100, "USD")]
        (outcomeOf AssetAcquisition ["asset_acquisition", "asset_disposal", "borrowing"])
    , Everyday
        "trading a holding in to pay off a loan is a disposal"
        [(home, 60, "USD"), (stock, -100, "USD"), (loan, 40, "USD")]
        (outcomeOf AssetDisposal ["asset_acquisition", "asset_disposal", "repayment"])
    , Everyday
        "equal quantities of different commodities are not a transfer"
        [(stock, -10, "AAPL"), (home, 10, "TSLA"), (bank, -50, "USD")]
        (outcomeOf AssetAcquisition ["asset_acquisition", "asset_disposal"])
    , Everyday
        "a benefit paid by the employer is income"
        [(interest, 100, "USD"), (salary, -100, "USD")]
        (outcomeOf TransactionIncome ["expense", "income"])
    , Everyday
        "a loan written off is a repayment"
        [(loan, 100, "USD"), (salary, -100, "USD")]
        (outcomeOf Repayment ["debt_forgiveness", "income"])
    , Everyday
        "salary with a loan repayment withheld is income"
        [(bank, 900, "USD"), (loan, 100, "USD"), (salary, -1000, "USD")]
        (outcomeOf TransactionIncome ["income", "repayment"])
    , Everyday
        "a purchase with a discount is an expense"
        [("expenses:food", 100, "USD"), (salary, -20, "USD"), (bank, -80, "USD")]
        (outcomeOf TransactionExpense ["expense", "income"])
    , Everyday
        "a card purchase with a discount is an expense"
        [("expenses:food", 100, "USD"), (salary, -20, "USD"), (card, -80, "USD")]
        (outcomeOf TransactionExpense ["borrowing", "expense", "income"])
    , Everyday
        "depreciation in a currency seen nowhere else is an expense"
        [(interest, 100, "AED"), (home, -100, "AED")]
        (outcomeOf TransactionExpense ["expense"])
    , Everyday
        "closing the year to retained earnings is a transfer"
        [(salary, 100, "USD"), ("expenses:food", -60, "USD"), ("equity:retained", -40, "USD")]
        (outcomeOf TransactionTransfer ["expense_reversal", "income_reversal"])
    , Everyday
        "salary topped up by a loan is income"
        [(bank, 150, "USD"), (salary, -100, "USD"), (loan, -50, "USD")]
        (outcomeOf TransactionIncome ["borrowing", "income"])
    , Everyday
        "a balance adjustment is not an opening balance"
        [(bank, 5, "USD"), ("equity:balance adjustments", -5, "USD")]
        (outcomeOf TransactionTransfer [])
    , Everyday
        "opening balances may net to zero"
        [(bank, 100, "USD"), (loan, -100, "USD"), (openingAccount, 0, "USD")]
        (outcomeOf OpeningBalance [])
    , Everyday
        "currency exchanged through conversion postings is a transfer"
        [ (bank, -100, "USD")
        , ("equity:conversion", 100, "USD")
        , ("equity:conversion", -90, "EUR")
        , ("assets:savings", 90, "EUR")
        ]
        (outcomeOf TransactionTransfer ["asset_transfer"])
    ]
  where
    bank = "assets:cash:bank"
    home = "assets:property:home"
    stock = "assets:investments:stock"
    loan = "liabilities:loan:personal"
    card = "liabilities:card"
    interest = "expenses:financial:interest"
    salary = "income:salary"

effectsNamed :: TransactionClassification -> [Text]
effectsNamed = \case
    OpeningBalance -> []
    Borrowing -> ["borrowing"]
    Repayment -> ["repayment", "debt_forgiveness", "borrowing_reversal"]
    AssetAcquisition -> ["asset_acquisition"]
    AssetDisposal -> ["asset_disposal"]
    AssetReallocation -> ["asset_transfer"]
    TransactionIncome -> ["income", "income_reversal"]
    TransactionExpense -> ["expense", "expense_reversal"]
    TransactionTransfer -> ["asset_transfer", "refinancing"]
    Unclassified -> []

merge :: Hledger.Transaction -> Hledger.Transaction -> Hledger.Transaction
merge first second = withPostings (<> second.tpostings) first

withPostings ::
    ([Hledger.Posting] -> [Hledger.Posting]) -> Hledger.Transaction -> Hledger.Transaction
withPostings change transaction =
    transaction{Hledger.tpostings = change transaction.tpostings}

usd :: Text -> Decimal -> Hledger.Posting
usd account quantity =
    nullposting{Hledger.paccount = account, Hledger.pamount = mixed [dollars quantity]}

dollars :: Decimal -> Hledger.Amount
dollars quantity = (num quantity){Hledger.acommodity = "USD"}

plus :: Decimal -> Hledger.Posting -> Hledger.Posting
plus quantity posting = usd posting.paccount (quantityOf posting + quantity)

quantityOf :: Hledger.Posting -> Decimal
quantityOf posting = sum (fmap (.aquantity) (amountsRaw posting.pamount))
