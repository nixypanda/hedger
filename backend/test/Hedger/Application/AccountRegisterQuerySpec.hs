module Hedger.Application.AccountRegisterQuerySpec (
    accountRegisterQuerySpec,
) where

import Data.Decimal (Decimal)
import Data.Text (Text)
import Data.Time (Day, fromGregorian)
import Hedgehog (Gen, Property, annotateShow, cover, evalEither, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, testCase)
import Test.Tasty.Hedgehog (testProperty)

import Hledger.Data.Amount (amounts)
import Hledger.Data.Types qualified as Hledger

import Hedger.Application.AccountRegisterQuery (
    RegisterEntry (..),
    RegisterPage (..),
    RegisterPageRequest (..),
    registerPage,
 )
import Hedger.Application.PageRequest (
    DateRange,
    PageLimit,
    allDates,
    maximumPageLimit,
    mkDateRange,
    mkPageLimit,
 )
import Hedger.Domain.Error (AppError)
import Hedger.Domain.Snapshot (Snapshot (..), mkSnapshot)
import Hedger.Generators (
    LedgerEntry (..),
    displayCommodity,
    equityAccount,
    genLedgerEntries,
    genPriceDirective,
    typedSnapshot,
 )

accountRegisterQuerySpec :: TestTree
accountRegisterQuerySpec =
    testGroup
        "account register"
        [ testProperty
            "a dated register is the matching part of the full register, balances included"
            datedRegisterIsPartOfFull
        , testProperty "paging a dated register changes nothing" pagingIsTransparent
        , testCase "lists the newest entry first, each with its balance at the time" newestFirst
        , testCase "displays a foreign holding at the price of the day" displaysValuedBalance
        ]

datedRegisterIsPartOfFull :: Property
datedRegisterIsPartOfFull =
    property $ do
        entries <- forAll genRegisterEntries
        from <- forAll (Gen.element (fmap (.entryDay) entries))
        until' <- forAll (Gen.maybe (Gen.element (filter (>= from) (fmap (.entryDay) entries))))
        range <- evalEither (mkDateRange (Just from) until')
        prices <- forAll (genPrices entries)
        let snapshot = pricedSnapshot prices entries
        full <- evalEither (register snapshot allDates maximumPageLimit Nothing)
        dated <- evalEither (register snapshot range maximumPageLimit Nothing)
        cover 30 "history before the range" (any ((< from) . (.entryDay)) entries)
        annotateShow (rows full)
        rows dated === filter (\row -> within from until' row.rowDay) (rows full)
  where
    within from until' day = day >= from && maybe True (day <=) until'

pagingIsTransparent :: Property
pagingIsTransparent =
    property $ do
        entries <- forAll genRegisterEntries
        from <- forAll (Gen.element (fmap (.entryDay) entries))
        range <- evalEither (mkDateRange (Just from) Nothing)
        limit <- evalEither . mkPageLimit =<< forAll (Gen.integral (Range.linear 1 5))
        let snapshot = typedSnapshot entries
        whole <- evalEither (register snapshot range maximumPageLimit Nothing)
        paged <- evalEither (allPages snapshot range limit Nothing)
        paged === rows whole

newestFirst :: Assertion
newestFirst =
    assertEqual "days and balances" (Right expected) $
        fmap
            (fmap (\row -> (row.rowDay, row.rowRaw.balance)) . rows)
            (register (typedSnapshot entries) allDates maximumPageLimit Nothing)
  where
    expected =
        [ (later, [(displayCommodity, 17)])
        , (later, [(displayCommodity, 15)])
        , (earlier, [(displayCommodity, 10)])
        ]
    entries = [deposit earlier 10, deposit later 5, deposit later 2]
    earlier = fromGregorian 2024 1 5
    later = fromGregorian 2024 1 6
    deposit entryDay entryQuantity =
        LedgerEntry
            { entryDay
            , entryPostingDay = Nothing
            , entryTo = registeredAccount
            , entryFrom = equityAccount
            , entryQuantity
            , entryCommodity = displayCommodity
            }

displaysValuedBalance :: Assertion
displaysValuedBalance =
    assertEqual "raw and displayed balance" (Right [([("EUR", 10)], [("USD", 30)])]) $
        fmap
            (fmap (\row -> (row.rowRaw.balance, row.rowDisplayed.balance)) . rows)
            (register snapshot allDates maximumPageLimit Nothing)
  where
    snapshot = pricedSnapshot [(day, 3)] [holding]
    day = fromGregorian 2024 1 5
    holding =
        LedgerEntry
            { entryDay = day
            , entryPostingDay = Nothing
            , entryTo = registeredAccount
            , entryFrom = equityAccount
            , entryQuantity = 10
            , entryCommodity = "EUR"
            }

allPages :: Snapshot -> DateRange -> PageLimit -> Maybe Text -> Either AppError [Row]
allPages snapshot range limit cursor = do
    page <- register snapshot range limit cursor
    rest <- maybe (Right []) (allPages snapshot range limit . Just) page.nextCursor
    pure (rows page <> rest)

genRegisterEntries :: Gen [LedgerEntry]
genRegisterEntries = genLedgerEntries >>= traverse onRegisteredAccount
  where
    onRegisteredAccount entry = do
        entryCommodity <- Gen.element [displayCommodity, "EUR"]
        pure
            entry
                { entryTo = registeredAccount
                , entryFrom = equityAccount
                , entryPostingDay = Nothing
                , entryCommodity
                }

-- | Changing prices make displayed balances differ from raw ones.
genPrices :: [LedgerEntry] -> Gen [(Day, Integer)]
genPrices entries =
    Gen.subsequence (fmap (.entryDay) entries)
        >>= traverse (\day -> (day,) <$> Gen.integral (Range.linear 1 100))

pricedSnapshot :: [(Day, Integer)] -> [LedgerEntry] -> Snapshot
pricedSnapshot prices entries =
    mkSnapshot
        snapshot.journal
            { Hledger.jpricedirectives =
                [genPriceDirective day "EUR" (fromInteger price) | (day, price) <- prices]
            }
        snapshot.revision
  where
    snapshot = typedSnapshot entries

registeredAccount :: Text
registeredAccount = "assets:bank:checking"

register ::
    Snapshot -> DateRange -> PageLimit -> Maybe Text -> Either AppError RegisterPage
register snapshot dateRange limit cursor =
    registerPage
        snapshot
        displayCommodity
        RegisterPageRequest
            { account = registeredAccount
            , commodity = Nothing
            , dateRange
            , limit
            , cursor
            }

data Row = Row
    { rowIndex :: Integer
    , rowDay :: Day
    , rowRaw :: Movement
    , rowDisplayed :: Movement
    }
    deriving stock (Eq, Show)

data Movement = Movement
    { change :: [(Text, Decimal)]
    , balance :: [(Text, Decimal)]
    }
    deriving stock (Eq, Show)

rows :: RegisterPage -> [Row]
rows page = fmap toRow page.entries
  where
    toRow entry =
        let (transaction, _, _, _, _, _) = entry.rawItem
         in Row
                { rowIndex = transaction.tindex
                , rowDay = transaction.tdate
                , rowRaw = movement entry.rawItem
                , rowDisplayed = movement entry.displayItem
                }
    movement (_, _, _, _, change, balance) =
        Movement{change = quantities change, balance = quantities balance}
    quantities mixedAmount =
        [ (amount.acommodity, amount.aquantity)
        | amount <- amounts mixedAmount
        , amount.aquantity /= 0
        ]
