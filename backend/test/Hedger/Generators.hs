module Hedger.Generators (
    genTransaction,
    genTransactions,

    -- * Ledgers
    Intent (..),
    genIntentTransaction,
    genSnapshot,
    LedgerEntry (..),
    genLedgerEntries,
    typedSnapshot,
    pricedSnapshot,
    genPricedLedger,
    accountTypeOf,
    accountsOfTypes,
    equityAccount,
    genPriceDirective,

    -- * Amounts and commodities
    displayCommodity,
    otherCommodities,
    genCommodity,
    genQuantity,
    genAmount,
    genMixedAmount,

    -- * Calendar
    genYear,
    genMonth,
    genDay,
    formatYearMonth,
    genCadence,
    genFiscalStart,

    -- * Accounts
    genAccountComponent,
    genQualifiedAccountName,

    -- * Investment mappings
    genPerformanceRole,
    genInvestmentMapping,
    genDisjointMappingSet,
) where

import Data.Decimal (Decimal, realFracToDecimal)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day (ModifiedJulianDay), addDays, fromGregorian)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import Hledger.Data.Amount (mixed, num)
import Hledger.Data.Journal (nulljournal)
import Hledger.Data.Posting (nullposting)
import Hledger.Data.Transaction (nulltransaction, txnTieKnot)
import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.Investment (
    AccountName,
    AssetAccount,
    InvestmentMapping (..),
    PerformanceAccount (..),
    PerformanceRole (..),
    mkAccountName,
    mkAssetAccount,
 )
import Hedger.Domain.Period (Cadence (..), MonthOfYear, mkMonthOfYear)
import Hedger.Domain.Snapshot (Snapshot, mkSnapshot)

genCadence :: Gen Cadence
genCadence =
    Gen.choice [pure EveryMonth, EveryFiscalYear <$> genFiscalStart]

genFiscalStart :: Gen MonthOfYear
genFiscalStart = Gen.element (mapMaybe mkMonthOfYear [1 .. 12])

genTransaction :: Gen Hledger.Transaction
genTransaction = do
    day <- ModifiedJulianDay <$> Gen.integral (Range.linear 40000 80000)
    index <- Gen.integral (Range.linear 0 100000)
    description <- genText (Range.linear 1 50)
    postings <- Gen.list (Range.linear 1 4) genPosting
    pure
        nulltransaction
            { Hledger.tdate = day
            , Hledger.tindex = index
            , Hledger.tdescription = description
            , Hledger.tpostings = postings
            }

genPosting :: Gen Hledger.Posting
genPosting = do
    account <- genText (Range.linear 1 30)
    amount <- Gen.integral (Range.linear (-1000000) 1000000)
    pure nullposting{Hledger.paccount = account, Hledger.pamount = mixed [num (fromInteger amount)]}

genTransactions :: Range.Range Int -> Gen [Hledger.Transaction]
genTransactions range = Gen.list range genTransaction

genText :: Range.Range Int -> Gen Text.Text
genText range = Text.pack <$> Gen.list range Gen.alphaNum

-- Ledgers

{- | The intended classification of a generated transaction: the
'Hedger.Domain.Internal.Transaction.TransactionClassification' constructor
that 'genIntentTransaction' targets.
-}
data Intent
    = ExpenseIntent
    | IncomeIntent
    | TransferIntent
    | OpeningIntent
    | AcquisitionIntent
    | DisposalIntent
    | ReallocationIntent
    | BorrowingIntent
    | RepaymentIntent
    deriving stock (Eq, Show, Enum, Bounded)

-- | Account names whose inferred hledger types drive classification.
cashAccountNames :: [Text]
cashAccountNames = ["assets:cash:bank", "assets:checking", "assets:savings"]

nonCashAssetAccountNames :: [Text]
nonCashAssetAccountNames =
    ["assets:investments:stock", "assets:investments:fund", "assets:property:home"]

liabilityAccountNames :: [Text]
liabilityAccountNames = ["liabilities:loan:personal", "liabilities:card"]

incomeAccountNames :: [Text]
incomeAccountNames = ["income:salary", "income:capital:gains"]

expenseAccountNames :: [Text]
expenseAccountNames = ["expenses:food", "expenses:financial:interest"]

openingEquityAccountName :: Text
openingEquityAccountName = "equity:opening"

{- | Builds a small, balanced transaction whose account types make
'Hedger.Domain.Internal.Transaction.classificationFor' return the classification
implied by the argument.
-}
genIntentTransaction :: Intent -> Gen Hledger.Transaction
genIntentTransaction intent = do
    day <- genLedgerDate
    magnitude <- genMagnitude
    postings <- genIntentPostings intent magnitude
    pure
        nulltransaction
            { Hledger.tdate = day
            , Hledger.tpostings = postings
            }

{- | A date spanning roughly January 2024 through February 2025.
Must span under 24 months, the length of the monthly timeline.
-}
genLedgerDate :: Gen Day
genLedgerDate =
    addDays <$> Gen.integral (Range.linear 0 397) <*> pure (fromGregorian 2024 1 1)

-- | A strictly positive magnitude; callers apply the sign their recipe requires.
genMagnitude :: Gen Decimal
genMagnitude = fromInteger <$> Gen.integral (Range.linear 1 1000000)

-- | A posting for the display commodity.
intentPosting :: Text -> Decimal -> Hledger.Posting
intentPosting account quantity =
    nullposting
        { Hledger.paccount = account
        , Hledger.pamount = mixed [(num quantity){Hledger.acommodity = displayCommodity}]
        }

genIntentPostings :: Intent -> Decimal -> Gen [Hledger.Posting]
genIntentPostings intent magnitude = case intent of
    ExpenseIntent -> do
        expense <- Gen.element expenseAccountNames
        cash <- Gen.element cashAccountNames
        pure [intentPosting expense magnitude, intentPosting cash (negate magnitude)]
    IncomeIntent -> do
        income <- Gen.element incomeAccountNames
        cash <- Gen.element cashAccountNames
        pure [intentPosting income (negate magnitude), intentPosting cash magnitude]
    TransferIntent -> do
        (from, to) <- genTwoDistinct cashAccountNames
        pure [intentPosting from (negate magnitude), intentPosting to magnitude]
    OpeningIntent -> do
        cash <- Gen.element cashAccountNames
        pure
            [ intentPosting openingEquityAccountName (negate magnitude)
            , intentPosting cash magnitude
            ]
    AcquisitionIntent -> do
        cash <- Gen.element cashAccountNames
        asset <- Gen.element nonCashAssetAccountNames
        pure [intentPosting cash (negate magnitude), intentPosting asset magnitude]
    DisposalIntent -> do
        asset <- Gen.element nonCashAssetAccountNames
        cash <- Gen.element cashAccountNames
        pure [intentPosting asset (negate magnitude), intentPosting cash magnitude]
    ReallocationIntent -> do
        (from, to) <- genTwoDistinct nonCashAssetAccountNames
        pure [intentPosting from (negate magnitude), intentPosting to magnitude]
    BorrowingIntent -> do
        liability <- Gen.element liabilityAccountNames
        cash <- Gen.element cashAccountNames
        pure [intentPosting liability (negate magnitude), intentPosting cash magnitude]
    RepaymentIntent -> do
        cash <- Gen.element cashAccountNames
        liability <- Gen.element liabilityAccountNames
        pure [intentPosting cash (negate magnitude), intentPosting liability magnitude]

-- | Two distinct elements of a pool that has at least two members.
genTwoDistinct :: (Eq value) => [value] -> Gen (value, value)
genTwoDistinct values = do
    first <- Gen.element values
    second <- Gen.element (filter (/= first) values)
    pure (first, second)

{- | A whole ledger: a nonempty list of transactions drawn from a random
nonempty subset of 'Intent's (with repetitions), packaged as a 'Snapshot'.
Postings are tied to their transactions; without that they have no date and fall
outside every report.
-}
genSnapshot :: Gen Snapshot
genSnapshot = do
    intents <- Gen.list (Range.linear 1 24) (Gen.element [minBound .. maxBound])
    transactions <- traverse genIntentTransaction intents
    pure (mkSnapshot nulljournal{Hledger.jtxns = fmap txnTieKnot transactions} "md5:synthetic")

{- | One unit of movement between two accounts, signed from the first account's
side. Either sign is generated for every pair, so refunds, income reversals and
liabilities in credit all occur.
-}
data LedgerEntry = LedgerEntry
    { entryDay :: Day
    , entryPostingDay :: Maybe Day
    , entryTo :: Text
    , entryFrom :: Text
    , entryQuantity :: Decimal
    , entryCommodity :: Text
    }
    deriving stock (Eq, Show)

{- | Accounts whose types are declared by the journal; the names of the last few
say nothing about their type.
-}
typedAccounts :: [(Text, Hledger.AccountType)]
typedAccounts =
    [ ("assets:bank:checking", Hledger.Cash)
    , ("assets:property:home", Hledger.Asset)
    , ("liabilities:card", Hledger.Liability)
    , ("liabilities:loan:home", Hledger.Liability)
    , ("income:salary", Hledger.Revenue)
    , ("income:gains", Hledger.Gain)
    , ("expenses:food", Hledger.Expense)
    , ("expenses:travel:rail", Hledger.Expense)
    , (equityAccount, Hledger.Equity)
    , ("caixa", Hledger.Cash)
    , ("divida:carro", Hledger.Liability)
    , ("receitas:renda", Hledger.Revenue)
    , ("despesas:casa", Hledger.Expense)
    ]

accountTypeOf :: Text -> Maybe Hledger.AccountType
accountTypeOf account = lookup account typedAccounts

accountsOfTypes :: [Hledger.AccountType] -> [Text]
accountsOfTypes types =
    [account | (account, accountType) <- typedAccounts, accountType `elem` types]

equityAccount :: Text
equityAccount = "equity:owner"

genLedgerEntries :: Gen [LedgerEntry]
genLedgerEntries = Gen.list (Range.linear 1 16) genLedgerEntry

genLedgerEntry :: Gen LedgerEntry
genLedgerEntry = do
    entryDay <- genLedgerDate
    entryPostingDay <- Gen.maybe (flip addDays entryDay <$> signedUpTo 60)
    (entryTo, entryFrom) <- genTwoDistinct (fmap fst typedAccounts)
    entryQuantity <- fromInteger <$> Gen.filter (/= 0) (signedUpTo 10000)
    pure LedgerEntry{entryCommodity = displayCommodity, ..}
  where
    signedUpTo limit = Gen.integral (Range.linearFrom 0 (negate limit) limit)

typedSnapshot :: [LedgerEntry] -> Snapshot
typedSnapshot = pricedSnapshot []

-- | Entries in two currencies, one of which gains prices as time passes.
genPricedLedger :: Gen ([Hledger.PriceDirective], [LedgerEntry])
genPricedLedger =
    (,)
        <$> Gen.list (Range.linear 0 6) genPrice
        <*> Gen.list (Range.linear 1 16) entry
  where
    foreignCommodity = "EUR"
    genPrice = do
        day <- genLedgerDate
        genPriceDirective day foreignCommodity . fromInteger <$> Gen.integral (Range.linear 1 9)
    entry = do
        entryCommodity <- Gen.element [displayCommodity, foreignCommodity]
        plain <- genLedgerEntry
        pure plain{entryCommodity}

pricedSnapshot :: [Hledger.PriceDirective] -> [LedgerEntry] -> Snapshot
pricedSnapshot prices entries =
    mkSnapshot
        nulljournal
            { Hledger.jaccounttypes = Map.fromList typedAccounts
            , Hledger.jpricedirectives = prices
            , Hledger.jtxns = zipWith entryTransaction [1 ..] entries
            }
        "md5:typed"

entryTransaction :: Integer -> LedgerEntry -> Hledger.Transaction
entryTransaction index entry =
    txnTieKnot
        nulltransaction
            { Hledger.tindex = index
            , Hledger.tdate = entry.entryDay
            , Hledger.tpostings =
                [ side entry.entryTo entry.entryQuantity
                , side entry.entryFrom (negate entry.entryQuantity)
                ]
            }
  where
    side account quantity =
        nullposting
            { Hledger.paccount = account
            , Hledger.pdate = entry.entryPostingDay
            , Hledger.pamount = mixed [(num quantity){Hledger.acommodity = entry.entryCommodity}]
            }

{- | A price directive stating that one unit of @symbol@ is worth @price@ units
of the display commodity.
-}
genPriceDirective :: Day -> Text -> Decimal -> Hledger.PriceDirective
genPriceDirective day symbol price =
    Hledger.PriceDirective
        { Hledger.pdsourcepos = Hledger.nullsourcepos
        , Hledger.pddate = day
        , Hledger.pdcommodity = symbol
        , Hledger.pdamount = (num price){Hledger.acommodity = displayCommodity}
        }

-- | The commodity that valuation tests project into.
displayCommodity :: Text
displayCommodity = "USD"

-- | Foreign commodities that valuation tests treat as unconvertible.
otherCommodities :: [Text]
otherCommodities = ["EUR", "GBP", "JPY"]

-- | Picks the display commodity or one of a small pool of foreign commodities.
genCommodity :: Gen Text
genCommodity = Gen.element (displayCommodity : otherCommodities)

{- | A quantity spanning both ordinary magnitudes and the tiny, near-zero
magnitudes that exercise negligible-amount thresholds.
-}
genQuantity :: Gen Decimal
genQuantity =
    Gen.choice
        [ realFracToDecimal 6 <$> Gen.double (Range.linearFrac (-1000000) 1000000)
        , realFracToDecimal 6 <$> Gen.double (Range.linearFrac (-0.000005) 0.000005)
        ]

genAmount :: Gen Hledger.Amount
genAmount = do
    commodity <- genCommodity
    quantity <- genQuantity
    pure (num quantity){Hledger.acommodity = commodity}

genMixedAmount :: Gen Hledger.MixedAmount
genMixedAmount = mixed <$> Gen.list (Range.linear 0 6) genAmount

-- Calendar
genYear :: Gen Integer
genYear = Gen.integral (Range.linear 1 9999)

genMonth :: Gen Int
genMonth = Gen.integral (Range.linear 1 12)

genDayOfMonth :: Gen Int
genDayOfMonth = Gen.integral (Range.linear 1 31)

-- | A valid calendar day; 'fromGregorian' clips an out-of-range day-of-month.
genDay :: Gen Day
genDay = fromGregorian <$> genYear <*> genMonth <*> genDayOfMonth

formatYearMonth :: Integer -> Int -> Text
formatYearMonth year month = Text.pack (show year <> "-" <> pad2 month)
  where
    pad2 value =
        if value < 10
            then "0" <> show value
            else show value

-- Accounts
genAccountComponent :: Gen Text
genAccountComponent = Text.pack <$> Gen.list (Range.linear 1 8) Gen.alphaNum

-- | A fully-qualified account name (at least two components) under a chosen top-level segment.
genQualifiedAccountName :: Text -> Gen Text
genQualifiedAccountName topSegment = do
    subs <- Gen.list (Range.linear 1 3) genAccountComponent
    pure (Text.intercalate ":" (topSegment : subs))

mkAssetAccountOrError :: Text -> AssetAccount
mkAssetAccountOrError = either (error . Text.unpack) id . mkAssetAccount

mkAccountNameOrError :: Text -> AccountName
mkAccountNameOrError = either (error . Text.unpack) id . mkAccountName

-- Investment mappings
genPerformanceRole :: Gen PerformanceRole
genPerformanceRole = Gen.element [Interest, Dividend, RealisedGain, Fee, OtherIncome]

performanceSegments :: [Text]
performanceSegments = ["income", "expenses", "liabilities", "equity"]

{- | A single, arbitrary investment mapping. Not guaranteed to be disjoint from any other
mapping; use 'genDisjointMappingSet' when a whole valid set is needed.
-}
genInvestmentMapping :: Gen InvestmentMapping
genInvestmentMapping = do
    assetAccount <- mkAssetAccountOrError <$> genQualifiedAccountName "assets"
    performanceAccounts <- Gen.list (Range.linear 0 3) genPerformanceAccount
    pure InvestmentMapping{assetAccount, performanceAccounts}
  where
    genPerformanceAccount = do
        segment <- Gen.element ("assets" : performanceSegments)
        account <- mkAccountNameOrError <$> genQualifiedAccountName segment
        role <- genPerformanceRole
        pure PerformanceAccount{account, role}

{- | A set of investment mappings whose asset accounts are pairwise non-nested and whose
performance-account scopes are pairwise non-overlapping, so
'Hedger.Domain.Investment.mkInvestmentMappings'
accepts it.
-}
genDisjointMappingSet :: Gen [InvestmentMapping]
genDisjointMappingSet = do
    mappingCount <- Gen.integral (Range.linear 1 5)
    assetLeaves <- Set.toList <$> Gen.set (Range.singleton mappingCount) genAccountComponent
    counts <- Gen.list (Range.singleton mappingCount) (Gen.integral (Range.linear 0 3))
    performanceAccounts <- genDistinctPerformanceAccounts (sum counts)
    let performanceChunks = chunksByCounts counts performanceAccounts
    pure
        ( zipWith
            ( \leaf chunk ->
                InvestmentMapping
                    { assetAccount = mkAssetAccountOrError ("assets:" <> leaf)
                    , performanceAccounts = chunk
                    }
            )
            assetLeaves
            performanceChunks
        )

genDistinctPerformanceAccounts :: Int -> Gen [PerformanceAccount]
genDistinctPerformanceAccounts total = do
    leaves <- Set.toList <$> Gen.set (Range.singleton total) genAccountComponent
    segments <- Gen.list (Range.singleton total) (Gen.element performanceSegments)
    roles <- Gen.list (Range.singleton total) genPerformanceRole
    pure (zipWith3 toPerformanceAccount segments leaves roles)
  where
    toPerformanceAccount segment leaf role =
        PerformanceAccount{account = mkAccountNameOrError (segment <> ":" <> leaf), role}

chunksByCounts :: [Int] -> [value] -> [[value]]
chunksByCounts [] _ = []
chunksByCounts (count : counts) values =
    let (chunk, rest) = splitAt count values
     in chunk : chunksByCounts counts rest
