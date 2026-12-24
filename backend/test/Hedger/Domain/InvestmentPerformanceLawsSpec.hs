module Hedger.Domain.InvestmentPerformanceLawsSpec (
    investmentPerformanceLawsSpec,
) where

import Data.Decimal (Decimal)
import Data.Foldable (for_)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, addDays, fromGregorian)
import Hedgehog (
    Gen,
    Property,
    PropertyT,
    annotateShow,
    assert,
    cover,
    discard,
    forAll,
    property,
    (===),
 )
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

import Hledger.Data.Amount (mixed, num)
import Hledger.Data.Journal (nulljournal)
import Hledger.Data.Posting (nullposting)
import Hledger.Data.Transaction (nulltransaction, txnTieKnot)
import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.Investment
import Hedger.Domain.InvestmentPerformance (
    InvestmentSummary,
    prepareInvestmentPerformance,
    summaryAtPrepared,
    summaryAttributedIncome,
    summaryFees,
    summaryGainLoss,
    summaryMarketValue,
    summaryNetContribution,
    summaryPurchaseCost,
    summaryRealisedGain,
    summaryRetainedIncome,
    summaryTotalProfit,
    summaryXirr,
 )
import Hedger.Domain.Snapshot (Snapshot, mkSnapshot)

investmentPerformanceLawsSpec :: TestTree
investmentPerformanceLawsSpec =
    testGroup
        "investment performance laws"
        [ testProperty "profit is value plus money taken out less money put in" profitIsMoneyMade
        , testProperty "the parts of value and of profit add up" partsAddUp
        , testProperty "a deposit that was withdrawn leaves no cost behind" withdrawnDepositIsGone
        , testProperty "a sold holding keeps its past gains" closedPositionsKeepGains
        , testProperty "trading in two halves changes nothing" halvesChangeNothing
        , testProperty "a better sale price only raises realised gain" salePriceIsGain
        , testProperty "booking the gain on a sale changes nothing" bookingChangesNothing
        , testProperty "moving a holding within the portfolio changes nothing" movesChangeNothing
        , testProperty "a later price changes neither cost nor contribution" pricesAreNotCost
        , testProperty "a stock split changes no amount of money" splitsChangeNothing
        , testProperty "a constant exchange rate scales every amount" displayCurrencyScales
        , testProperty "two sales in one transaction are two sales" jointSalesAreSeparate
        , testProperty "income kept in an account is not its cost" keptIncomeIsNotCost
        , testProperty "a withdrawal takes the same share of cost and income" withdrawalTakesShare
        , testProperty "a stated cost decides the gain" statedCostDecides
        , testProperty "closing at a stated cost leaves nothing" closingAtStatedCost
        , testProperty "a later exchange rate is not a cost" ratesAreNotCost
        , testProperty "a day may list the sale first" saleMayComeFirst
        , testProperty "the parts of the portfolio add up to it" partsOfThePortfolioAddUp
        , testProperty
            "a gain booked for one of two sales is its own"
            (jointBookingsAreSeparate (const AtPrice))
        , testProperty "gains booked for two sales stay apart" (jointBookingsAreSeparate AtCost)
        , testProperty "covering an oversell leaves only the surplus" coveredShortLeavesSurplus
        , testProperty "a gain account need not be mapped" gainAccountNeedNotBeMapped
        ]

-- | What happened, with the money each event moves between investor and portfolio.
data Event
    = Buy Stock Decimal Decimal Currency
    | BuyWithBrokerCash Stock Decimal Decimal
    | Sell Stock Decimal Decimal Booking
    | SellBoth Decimal Decimal Decimal Decimal
    | DividendToBank Stock Decimal Currency
    | DividendToBrokerCash Stock Decimal
    | BrokerFee Decimal
    | BrokerDeposit Decimal
    | FixedDeposit Decimal
    | FixedDepositInterest Decimal Decimal
    | FixedDepositWithdrawal Decimal
    | Move Stock Decimal
    | Split Stock Decimal Decimal
    | Price Stock Decimal
    | DollarRate Decimal
    deriving stock (Eq, Show)

data Stock = Alpha | Beta
    deriving stock (Bounded, Enum, Eq, Ord, Show)

data Currency = Rupees | Dollars
    deriving stock (Bounded, Enum, Eq, Show)

{- | How a sale is written: at its price, or at the given cost with the rest
booked as a gain.
-}
data Booking = AtPrice | AtCost Decimal
    deriving stock (Eq, Show)

data World = World
    { units :: Map.Map Stock Decimal
    , prices :: Map.Map Stock Decimal
    , firstCosts :: Map.Map Stock Decimal
    , brokerCash :: Decimal
    , deposit :: Decimal
    , dollarRate :: Decimal
    , moneyOut :: Decimal
    }
    deriving stock (Eq, Show)

startingWorld :: World
startingWorld =
    World
        { units = Map.empty
        , prices = Map.fromList [(stock, 100) | stock <- [minBound .. maxBound]]
        , firstCosts = Map.empty
        , brokerCash = 0
        , deposit = 0
        , dollarRate = 80
        , moneyOut = 0
        }

held :: Stock -> World -> Decimal
held stock world = Map.findWithDefault 0 stock world.units

happen :: World -> Event -> World
happen world event =
    case event of
        Buy stock quantity price currency ->
            let cost = quantity * price * rateOf currency
             in gain stock quantity (price * rateOf currency) (out (negate cost))
        BuyWithBrokerCash stock quantity price ->
            gain
                stock
                quantity
                price
                world{brokerCash = world.brokerCash - quantity * price}
        Sell stock quantity price _ -> lose stock quantity (out (quantity * price))
        SellBoth alphaUnits alphaPrice betaUnits betaPrice ->
            lose Alpha alphaUnits . lose Beta betaUnits $
                out (alphaUnits * alphaPrice + betaUnits * betaPrice)
        DividendToBank _ amount currency -> out (amount * rateOf currency)
        DividendToBrokerCash _ amount -> world{brokerCash = world.brokerCash + amount}
        BrokerFee amount -> out (negate amount)
        BrokerDeposit amount -> (out (negate amount)){brokerCash = world.brokerCash + amount}
        FixedDeposit amount -> (out (negate amount)){deposit = world.deposit + amount}
        FixedDepositInterest amount tax -> (out tax){deposit = world.deposit + amount - tax}
        FixedDepositWithdrawal amount -> (out amount){deposit = world.deposit - amount}
        Move{} -> world
        Split stock quantity price ->
            world
                { units = Map.insertWith (+) stock quantity world.units
                , prices = Map.insert stock price world.prices
                }
        Price stock price -> world{prices = Map.insert stock price world.prices}
        DollarRate rate -> world{dollarRate = rate}
  where
    out amount = world{moneyOut = world.moneyOut + amount}
    rateOf Rupees = 1
    rateOf Dollars = world.dollarRate
    gain stock quantity price after =
        after
            { units = Map.insertWith (+) stock quantity after.units
            , firstCosts = Map.insertWith (\_ first -> first) stock price after.firstCosts
            }
    lose stock quantity after = after{units = Map.adjust (subtract quantity) stock after.units}

worldAfter :: [Event] -> World
worldAfter = List.foldl' happen startingWorld

valueOf :: World -> Decimal
valueOf world =
    world.brokerCash
        + world.deposit
        + sum (Map.intersectionWith (*) world.units world.prices)

{- | A history in which nothing is sold or spent that is not there. It opens
every account, since one that never held anything has no figures.
-}
genHistory :: Gen [Event]
genHistory = do
    opening <-
        sequence
            [ BrokerDeposit <$> genLarge
            , FixedDeposit <$> genLarge
            , Buy Alpha <$> genUnits <*> genPrice <*> pure Rupees
            , Buy Beta <$> genUnits <*> genPrice <*> pure Rupees
            ]
    (opening <>) <$> (go (worldAfter opening) =<< Gen.int (Range.linear 0 12))
  where
    go _ 0 = pure []
    go world remaining = do
        event <- genEvent world
        (event :) <$> go (happen world event) (remaining - 1)

genEvent :: World -> Gen Event
genEvent world =
    Gen.choice $
        [ Buy <$> genStock <*> genUnits <*> genPrice <*> pure Rupees
        , Buy <$> genStock <*> genUnits <*> Gen.element [1, 2, 5] <*> pure Dollars
        , BrokerFee <$> genSmall
        , BrokerDeposit <$> genLarge
        , FixedDeposit <$> genLarge
        , Price <$> genStock <*> genPrice
        , DollarRate <$> Gen.element [70, 80, 90]
        ]
            <> [ pure (BuyWithBrokerCash stock 4 25)
               | world.brokerCash >= 100
               , stock <- [Alpha]
               ]
            <> [ Sell stock <$> genPart quantity <*> genPrice <*> genBooking stock
               | (stock, quantity) <- owned
               ]
            <> [ DividendToBank stock <$> genSmall <*> Gen.enumBounded
               | (stock, _) <- owned
               ]
            <> [DividendToBrokerCash stock <$> genSmall | (stock, _) <- owned]
            <> [ FixedDepositInterest interest <$> Gen.element [0, 1]
               | world.deposit > 0
               , interest <- [10]
               ]
            <> [FixedDepositWithdrawal <$> genPart world.deposit | world.deposit > 0]
  where
    owned = [(stock, quantity) | (stock, quantity) <- Map.toList world.units, quantity > 0]
    genBooking stock =
        Gen.element (AtPrice : [AtCost cost | Just cost <- [Map.lookup stock world.firstCosts]])

genStock :: Gen Stock
genStock = Gen.enumBounded

genUnits, genPrice, genSmall, genLarge :: Gen Decimal
genUnits = fromInteger . (* 4) <$> Gen.integral (Range.linear 1 10)
genPrice = fromInteger . (* 10) <$> Gen.integral (Range.linear 1 30)
genSmall = fromInteger <$> Gen.integral (Range.linear 1 50)
genLarge = fromInteger . (* 100) <$> Gen.integral (Range.linear 1 20)

genPart :: Decimal -> Gen Decimal
genPart whole = Gen.element [whole / 4, whole / 2, whole]

-- * Laws

profitIsMoneyMade :: Property
profitIsMoneyMade =
    property $ do
        history <- forAll genHistory
        let world = worldAfter history
            summary = portfolioAfter history
        cover 10 "sold something" (any isSale history)
        summaryMarketValue summary `isAbout` valueOf world
        summaryTotalProfit summary `isAbout` (valueOf world + world.moneyOut)

partsAddUp :: Property
partsAddUp =
    property $ do
        history <- forAll genHistory
        scope <- forAll (Gen.element (Nothing : fmap Just scopes))
        let summary = summaryAfter scope history
            figure = known
            add = sum . fmap figure
        annotateShow (figures summary)
        assert (all isJust (figures summary))
        summaryMarketValue summary
            `isAbout` add
                [ summaryPurchaseCost summary
                , summaryRetainedIncome summary
                , summaryGainLoss summary
                ]
        summaryTotalProfit summary
            `isAbout` ( add
                            [ summaryGainLoss summary
                            , summaryRealisedGain summary
                            , summaryAttributedIncome summary
                            ]
                            - figure (summaryFees summary)
                      )
  where
    scopes = ["assets:broker", "assets:broker:alpha", "assets:broker:cash", "assets:fd"]

withdrawnDepositIsGone :: Property
withdrawnDepositIsGone =
    property $ do
        amount <- forAll genLarge
        interest <- forAll genSmall
        history <- forAll genHistory
        let earlier =
                [ FixedDeposit amount
                , FixedDepositInterest interest 0
                , FixedDepositWithdrawal (amount + interest)
                ]
            invested events =
                let summary = summaryAfter (Just depositAccount) events
                 in [summaryPurchaseCost summary, summaryRetainedIncome summary]
        invested (earlier <> history) `areAbout` invested history

-- | Selling at the market price turns an unrealised gain into a realised one.
closedPositionsKeepGains :: Property
closedPositionsKeepGains =
    property $ do
        history <- forAll genHistory
        stock <- forAll genStock
        let world = worldAfter history
            quantity = held stock world
            price = Map.findWithDefault 0 stock world.prices
            before = stockAfter stock history
            after = stockAfter stock (history <> [Sell stock quantity price AtPrice])
        if quantity == 0 then discard else pure ()
        cover 10 "had earned income" (summaryAttributedIncome before > Just 0)
        for_ [summaryMarketValue, summaryPurchaseCost, summaryRetainedIncome, summaryGainLoss] $
            \figure -> figure after `isAbout` 0
        summaryAttributedIncome after `isSameAs` summaryAttributedIncome before
        summaryFees after `isSameAs` summaryFees before
        summaryTotalProfit after `isSameAs` summaryTotalProfit before

halvesChangeNothing :: Property
halvesChangeNothing =
    property $ do
        history <- forAll genHistory
        figures (portfolioAfter (concatMap halve history))
            `areAbout` figures (portfolioAfter history)
  where
    halve event =
        case event of
            Buy stock quantity price currency -> twice (Buy stock (quantity / 2) price currency)
            Sell stock quantity price booking -> twice (Sell stock (quantity / 2) price booking)
            FixedDeposit amount -> twice (FixedDeposit (amount / 2))
            FixedDepositWithdrawal amount -> twice (FixedDepositWithdrawal (amount / 2))
            _ -> [event]
    twice event = [event, event]

salePriceIsGain :: Property
salePriceIsGain =
    property $ do
        history <- forAll genHistory
        later <- forAll (Gen.list (Range.linear 0 3) genNeutralEvent)
        (stock, quantity) <- forAll (genOwned (worldAfter history))
        price <- forAll genPrice
        extra <- forAll genPrice
        let sellingAt amount =
                portfolioAfter (history <> [Sell stock quantity amount AtPrice] <> later)
            lower = sellingAt price
            higher = sellingAt (price + extra)
            gained = quantity * extra
        summaryRealisedGain higher `isAbout` (known (summaryRealisedGain lower) + gained)
        summaryTotalProfit higher `isAbout` (known (summaryTotalProfit lower) + gained)
        summaryNetContribution higher `isAbout` (known (summaryNetContribution lower) - gained)
        unaffected higher `areAbout` unaffected lower
  where
    unaffected summary =
        fmap
            ($ summary)
            [ summaryMarketValue
            , summaryPurchaseCost
            , summaryRetainedIncome
            , summaryGainLoss
            , summaryAttributedIncome
            , summaryFees
            ]

-- | With one purchase its cost is the average, so both ways of writing agree.
bookingChangesNothing :: Property
bookingChangesNothing =
    property $ do
        quantity <- forAll genUnits
        cost <- forAll genPrice
        before <- forAll (Gen.list (Range.linear 0 3) genNeutralEvent)
        sold <- forAll (genPart quantity)
        price <- forAll genPrice
        after <- forAll (Gen.list (Range.linear 0 3) genNeutralEvent)
        let history booking =
                (Buy Alpha quantity cost Rupees : before)
                    <> (Sell Alpha sold price booking : after)
        figures (portfolioAfter (history (AtCost cost)))
            `areAbout` figures (portfolioAfter (history AtPrice))

movesChangeNothing :: Property
movesChangeNothing =
    property $ do
        history <- forAll genHistory
        (stock, quantity) <- forAll (genOwned (worldAfter history))
        figures (portfolioAfter (history <> [Move stock quantity]))
            `areAbout` figures (portfolioAfter history)

pricesAreNotCost :: Property
pricesAreNotCost =
    property $ do
        history <- forAll genHistory
        (stock, _) <- forAll (genOwned (worldAfter history))
        price <- forAll (Gen.filter (/= currentPrice stock history) genPrice)
        let before = portfolioAfter history
            after = portfolioAfter (history <> [Price stock price])
        assert (summaryMarketValue before /= summaryMarketValue after)
        paid after `areAbout` paid before
  where
    currentPrice stock history = Map.findWithDefault 0 stock (worldAfter history).prices

-- | The figures that only money changing hands can move.
paid :: InvestmentSummary -> [Maybe Decimal]
paid summary =
    fmap
        ($ summary)
        [ summaryPurchaseCost
        , summaryRetainedIncome
        , summaryNetContribution
        , summaryAttributedIncome
        , summaryRealisedGain
        , summaryFees
        ]

splitsChangeNothing :: Property
splitsChangeNothing =
    property $ do
        history <- forAll genHistory
        stock <- forAll genStock
        let world = worldAfter history
            quantity = held stock world
            split = Split stock quantity (Map.findWithDefault 0 stock world.prices / 2)
        if quantity == 0 then discard else pure ()
        figures (portfolioAfter (history <> [split])) `areAbout` figures (portfolioAfter history)

{- | The rate is a power of two, so that converting back and forth stays exact.
XIRR is a ratio and does not depend on the unit.
-}
displayCurrencyScales :: Property
displayCurrencyScales =
    property $ do
        history <- forAll (filter keepsRate <$> genHistory)
        let steady = DollarRate 4 : history
            inRupees = portfolioAfter steady
            inDollars = summaryIn "USD" Nothing steady
        cover 10 "sold something" (any isSale history)
        figures inDollars `areAbout` fmap (fmap (/ 4)) (figures inRupees)
        summaryXirr inDollars `isSameAs` summaryXirr inRupees
  where
    keepsRate event = case event of DollarRate{} -> False; _ -> True

jointSalesAreSeparate :: Property
jointSalesAreSeparate =
    property $ do
        history <- forAll genHistory
        let world = worldAfter history
            (alphas, betas) = (held Alpha world, held Beta world)
        if alphas == 0 || betas == 0 then discard else pure ()
        (alphaUnits, betaUnits) <- forAll ((,) <$> genPart alphas <*> genPart betas)
        (alphaPrice, betaPrice) <- forAll ((,) <$> genPrice <*> genPrice)
        let joint = history <> [SellBoth alphaUnits alphaPrice betaUnits betaPrice]
            separate =
                history
                    <> [ Sell Alpha alphaUnits alphaPrice AtPrice
                       , Sell Beta betaUnits betaPrice AtPrice
                       ]
        for_ [Alpha, Beta] $ \stock ->
            figures (stockAfter stock joint) `areAbout` figures (stockAfter stock separate)

keptIncomeIsNotCost :: Property
keptIncomeIsNotCost =
    property $ do
        history <- forAll genHistory
        amount <- forAll genSmall
        tax <- forAll (Gen.element [0, amount / 4])
        for_
            [ (depositAccount, FixedDepositInterest amount tax, amount - tax)
            , (brokerCashAccount, DividendToBrokerCash Alpha amount, amount)
            ]
            $ \(scope, event, kept) -> do
                let before = summaryAfter (Just scope) history
                    after = summaryAfter (Just scope) (history <> [event])
                summaryPurchaseCost after `isSameAs` summaryPurchaseCost before
                summaryRetainedIncome after `isAbout` (known (summaryRetainedIncome before) + kept)

withdrawalTakesShare :: Property
withdrawalTakesShare =
    property $ do
        history <- forAll genHistory
        interest <- forAll genSmall
        share <- forAll (Gen.element [0.25, 0.5])
        let earned = history <> [FixedDeposit 100, FixedDepositInterest interest 0]
            withdrawal = FixedDepositWithdrawal ((worldAfter earned).deposit * share)
            before = summaryAfter (Just depositAccount) earned
            after = summaryAfter (Just depositAccount) (earned <> [withdrawal])
        for_ [summaryPurchaseCost, summaryRetainedIncome] $ \figure ->
            figure after `isAbout` (known (figure before) * (1 - share))

-- | Two purchases of one stock, and a number of units that either could cover.
data TwoPurchases = TwoPurchases
    { purchases :: [Event]
    , purchaseCosts :: (Decimal, Decimal)
    , paidInTotal :: Decimal
    , unitsInTotal :: Decimal
    , unitsInEither :: Decimal
    }
    deriving stock (Show)

genTwoPurchases :: Gen TwoPurchases
genTwoPurchases = do
    (firstUnits, secondUnits) <- (,) <$> genUnits <*> genUnits
    (firstCost, secondCost) <- Gen.filter (uncurry (/=)) ((,) <$> genPrice <*> genPrice)
    pure
        TwoPurchases
            { purchases =
                [Buy Alpha firstUnits firstCost Rupees, Buy Alpha secondUnits secondCost Rupees]
            , purchaseCosts = (firstCost, secondCost)
            , paidInTotal = firstUnits * firstCost + secondUnits * secondCost
            , unitsInTotal = firstUnits + secondUnits
            , unitsInEither = min firstUnits secondUnits
            }

statedCostDecides :: Property
statedCostDecides =
    property $ do
        bought <- forAll genTwoPurchases
        cost <- forAll (Gen.element [fst bought.purchaseCosts, snd bought.purchaseCosts])
        price <- forAll (Gen.filter (/= cost) genPrice)
        let sold = bought.unitsInEither
            after = stockAfter Alpha (bought.purchases <> [Sell Alpha sold price (AtCost cost)])
        summaryRealisedGain after `isAbout` (sold * (price - cost))
        summaryPurchaseCost after `isAbout` (bought.paidInTotal - sold * cost)

closingAtStatedCost :: Property
closingAtStatedCost =
    property $ do
        bought <- forAll genTwoPurchases
        price <- forAll genPrice
        let units = bought.unitsInTotal
            sale = Sell Alpha units price (AtCost (fst bought.purchaseCosts))
            after = stockAfter Alpha (bought.purchases <> [sale])
        summaryPurchaseCost after `isAbout` 0
        summaryRealisedGain after `isAbout` (units * price - bought.paidInTotal)

ratesAreNotCost :: Property
ratesAreNotCost =
    property $ do
        history <- forAll genHistory
        bought <-
            forAll (Buy <$> genStock <*> genUnits <*> Gen.element [1, 2, 5] <*> pure Dollars)
        rate <- forAll (Gen.element [60, 100])
        paid (portfolioAfter (history <> [bought, DollarRate rate]))
            `areAbout` paid (portfolioAfter (history <> [bought]))

saleMayComeFirst :: Property
saleMayComeFirst =
    property $ do
        units <- forAll genUnits
        sold <- forAll (genPart units)
        (cost, price) <- forAll ((,) <$> genPrice <*> genPrice)
        let events = [Buy Alpha units cost Rupees, Sell Alpha sold price AtPrice]
        onOneDay (reverse events) `areAbout` onOneDay events
  where
    onOneDay events =
        figures (summaryOf (ledgerOn (repeat (fromGregorian 2024 1 2)) events) "INR" alpha)
    alpha = Just (stockAccount Alpha)

partsOfThePortfolioAddUp :: Property
partsOfThePortfolioAddUp =
    property $ do
        history <- forAll genHistory
        (stock, quantity) <- forAll (genOwned (worldAfter history))
        let moved = history <> [Move stock quantity]
            parts = [figures (summaryAfter (Just scope) moved) | scope <- scopes]
            total = Just . sum . fmap known
        figures (portfolioAfter moved) `areAbout` fmap total (List.transpose parts)
  where
    scopes = ["assets:broker", "assets:vault", depositAccount]

jointBookingsAreSeparate :: (Decimal -> Booking) -> Property
jointBookingsAreSeparate secondBooking =
    property $ do
        (alphaUnits, betaUnits) <- forAll ((,) <$> genUnits <*> genUnits)
        (alphaCost, betaCost) <- forAll ((,) <$> genPrice <*> genPrice)
        (alphaPrice, betaPrice) <- forAll ((,) <$> genPrice <*> genPrice)
        let bought = [Buy Alpha alphaUnits alphaCost Rupees, Buy Beta betaUnits betaCost Rupees]
            sales =
                [ Sell Alpha (alphaUnits / 2) alphaPrice (AtCost alphaCost)
                , Sell Beta (betaUnits / 2) betaPrice (secondBooking betaCost)
                ]
            joint = ledgerWith joinSales consecutiveDays (bought <> sales)
        for_ [Alpha, Beta] $ \stock ->
            figures (summaryOf joint "INR" (Just (stockAccount stock)))
                `areAbout` figures (stockAfter stock (bought <> sales))
  where
    joinSales transactions =
        case splitAt 2 transactions of
            (purchases, sale : others) ->
                purchases
                    <> [sale{Hledger.tpostings = concatMap (.tpostings) (sale : others)}]
            _ -> transactions

-- | What is bought beyond the cover is an ordinary holding, also for later purchases.
coveredShortLeavesSurplus :: Property
coveredShortLeavesSurplus =
    property $ do
        oversold <- forAll genUnits
        surplus <- forAll genUnits
        (soldAt, boughtAt) <- forAll ((,) <$> genPrice <*> genPrice)
        between <- forAll (Gen.list (Range.linear 0 3) genNeutralEvent)
        (more, moreAt) <- forAll ((,) <$> genUnits <*> genPrice)
        let after =
                stockAfter Alpha $
                    [Sell Alpha oversold soldAt AtPrice]
                        <> between
                        <> [ Buy Alpha (oversold + surplus) boughtAt Rupees
                           , Buy Alpha more moreAt Rupees
                           ]
        summaryPurchaseCost after `isAbout` (surplus * boughtAt + more * moreAt)
        summaryRealisedGain after `isAbout` (oversold * (soldAt - boughtAt))

gainAccountNeedNotBeMapped :: Property
gainAccountNeedNotBeMapped =
    property $ do
        (quantity, cost) <- forAll ((,) <$> genUnits <*> genPrice)
        between <- forAll (Gen.list (Range.linear 0 3) genNeutralEvent)
        sold <- forAll (genPart quantity)
        price <- forAll (Gen.filter (/= cost) genPrice)
        let events =
                [Buy Alpha quantity cost Rupees]
                    <> between
                    <> [Sell Alpha sold price (AtCost cost)]
            scopes = [Nothing, Just (stockAccount Alpha)]
            seen change =
                let ledger = ledgerWith change consecutiveDays events
                 in concatMap (figures . summaryOf ledger "INR") scopes
        seen (fmap bookedElsewhere) `areAbout` seen id
  where
    bookedElsewhere transaction =
        transaction{Hledger.tpostings = fmap renamed transaction.tpostings}
    renamed entry
        | "income:realised" `Text.isPrefixOf` entry.paccount =
            entry{Hledger.paccount = "income:trading"}
        | otherwise = entry

isSale :: Event -> Bool
isSale event = case event of Sell{} -> True; SellBoth{} -> True; _ -> False

-- | Events that leave the stocks held alone.
genNeutralEvent :: Gen Event
genNeutralEvent =
    Gen.choice
        [ BrokerFee <$> genSmall
        , BrokerDeposit <$> genLarge
        , FixedDeposit <$> genLarge
        , Price <$> genStock <*> genPrice
        ]

-- | A stock that is held, and part of the units; there is none in some worlds.
genOwned :: World -> Gen (Stock, Decimal)
genOwned world =
    case [(stock, quantity) | (stock, quantity) <- Map.toList world.units, quantity > 0] of
        [] -> Gen.discard
        owned -> do
            (stock, quantity) <- Gen.element owned
            (stock,) <$> genPart quantity

-- * Comparing figures

known :: Maybe Decimal -> Decimal
known = fromMaybe 0

figures :: InvestmentSummary -> [Maybe Decimal]
figures summary =
    fmap
        ($ summary)
        [ summaryMarketValue
        , summaryPurchaseCost
        , summaryRetainedIncome
        , summaryGainLoss
        , summaryAttributedIncome
        , summaryRealisedGain
        , summaryFees
        , summaryNetContribution
        , summaryTotalProfit
        ]

-- | Averages can be repeating decimals, so amounts may differ slightly.
isAbout :: Maybe Decimal -> Decimal -> PropertyT IO ()
isAbout actual expected = isSameAs actual (Just expected)

isSameAs :: Maybe Decimal -> Maybe Decimal -> PropertyT IO ()
isSameAs actual expected = areAbout [actual] [expected]

areAbout :: [Maybe Decimal] -> [Maybe Decimal] -> PropertyT IO ()
areAbout actual expected = do
    annotateShow (actual, expected)
    assert (length actual == length expected && and (zipWith close actual expected))
  where
    close (Just left) (Just right) = abs (left - right) <= 0.0001
    close left right = left == right

-- * The ledger of a history

portfolioAfter :: [Event] -> InvestmentSummary
portfolioAfter = summaryAfter Nothing

stockAfter :: Stock -> [Event] -> InvestmentSummary
stockAfter stock = summaryAfter (Just (stockAccount stock))

summaryAfter :: Maybe Text -> [Event] -> InvestmentSummary
summaryAfter = summaryIn "INR"

summaryIn :: Text -> Maybe Text -> [Event] -> InvestmentSummary
summaryIn commodity scope history = summaryOf (ledgerOf history) commodity scope

summaryOf :: Snapshot -> Text -> Maybe Text -> InvestmentSummary
summaryOf ledger commodity scope =
    summaryAtPrepared
        (prepareInvestmentPerformance ledger lastDay assetClasses mappings commodity)
        scope
        lastDay

-- | Every history is seen on the same day, whatever its length.
lastDay :: Day
lastDay = fromGregorian 2025 1 1

ledgerOf :: [Event] -> Snapshot
ledgerOf = ledgerOn consecutiveDays

consecutiveDays :: [Day]
consecutiveDays = [addDays offset (fromGregorian 2024 1 2) | offset <- [0 ..]]

ledgerOn :: [Day] -> [Event] -> Snapshot
ledgerOn = ledgerWith id

ledgerWith ::
    ([Hledger.Transaction] -> [Hledger.Transaction]) -> [Day] -> [Event] -> Snapshot
ledgerWith change days history =
    mkSnapshot
        nulljournal
            { Hledger.jaccounttypes = accountTypes
            , Hledger.jpricedirectives = concatMap fst entries
            , Hledger.jtxns =
                [ txnTieKnot transaction{Hledger.tindex = index}
                | (index, transaction) <- zip [1 ..] (change (concatMap snd entries))
                ]
            }
        "md5:laws"
  where
    entries = openingPrices : zipWith3 entriesOf days worlds history
    worlds = List.scanl' happen startingWorld history
    openingPrices =
        ( priceOn firstDay "USD" startingWorld.dollarRate
            : [ priceOn firstDay (symbol stock) price
              | (stock, price) <- Map.toList startingWorld.prices
              ]
        , []
        )
    firstDay = fromGregorian 2024 1 1

priceOn :: Day -> Text -> Decimal -> Hledger.PriceDirective
priceOn day commodity price =
    Hledger.PriceDirective
        { Hledger.pdsourcepos = Hledger.nullsourcepos
        , Hledger.pddate = day
        , Hledger.pdcommodity = commodity
        , Hledger.pdamount = quantityOf price "INR"
        }

entriesOf :: Day -> World -> Event -> ([Hledger.PriceDirective], [Hledger.Transaction])
entriesOf day world event =
    case event of
        Buy stock quantity price currency ->
            entry
                [ priced (stockAccount stock) (symbol stock) quantity price (code currency)
                , posting bank (negate (quantity * price)) (code currency)
                ]
        BuyWithBrokerCash stock quantity price ->
            entry
                [ priced (stockAccount stock) (symbol stock) quantity price "INR"
                , posting brokerCashAccount (negate (quantity * price)) "INR"
                ]
        Sell stock quantity price AtPrice ->
            entry
                [ priced (stockAccount stock) (symbol stock) (negate quantity) price "INR"
                , posting bank (quantity * price) "INR"
                ]
        Sell stock quantity price (AtCost cost) ->
            entry
                [ priced (stockAccount stock) (symbol stock) (negate quantity) cost "INR"
                , posting bank (quantity * price) "INR"
                , posting (gainsAccount stock) (quantity * (cost - price)) "INR"
                ]
        SellBoth alphaUnits alphaPrice betaUnits betaPrice ->
            entry
                [ priced (stockAccount Alpha) (symbol Alpha) (negate alphaUnits) alphaPrice "INR"
                , priced (stockAccount Beta) (symbol Beta) (negate betaUnits) betaPrice "INR"
                , posting bank (alphaUnits * alphaPrice + betaUnits * betaPrice) "INR"
                ]
        DividendToBank stock amount currency ->
            transfer bank (dividendsAccount stock) amount (code currency)
        DividendToBrokerCash stock amount ->
            transfer brokerCashAccount (dividendsAccount stock) amount "INR"
        BrokerFee amount -> transfer feesAccount bank amount "INR"
        BrokerDeposit amount -> transfer brokerCashAccount bank amount "INR"
        FixedDeposit amount -> transfer depositAccount bank amount "INR"
        FixedDepositInterest amount tax ->
            entry
                [ posting depositAccount (amount - tax) "INR"
                , posting "expenses:tax" tax "INR"
                , posting interestAccount (negate amount) "INR"
                ]
        FixedDepositWithdrawal amount -> transfer bank depositAccount amount "INR"
        Move stock quantity ->
            transfer ("assets:vault:" <> symbol stock) (stockAccount stock) quantity (symbol stock)
        Split stock quantity price ->
            ( [priceOn day (symbol stock) price]
            , snd (entry [priced (stockAccount stock) (symbol stock) quantity 0 "INR"])
            )
        Price stock price -> ([priceOn day (symbol stock) price], [])
        DollarRate rate -> ([priceOn day "USD" rate], [])
  where
    entry postings =
        ([], [nulltransaction{Hledger.tdate = day, Hledger.tpostings = postings}])
    transfer to from amount commodity =
        entry [posting to amount commodity, posting from (negate amount) commodity]
    code Rupees = "INR"
    code Dollars = "USD"

quantityOf :: Decimal -> Text -> Hledger.Amount
quantityOf quantity commodity = (num quantity){Hledger.acommodity = commodity}

posting :: Text -> Decimal -> Text -> Hledger.Posting
posting account quantity commodity =
    nullposting
        { Hledger.paccount = account
        , Hledger.pamount = mixed [quantityOf quantity commodity]
        }

priced :: Text -> Text -> Decimal -> Decimal -> Text -> Hledger.Posting
priced account commodity quantity price currency =
    nullposting
        { Hledger.paccount = account
        , Hledger.pamount =
            mixed
                [ (quantityOf quantity commodity)
                    { Hledger.acost = Just (Hledger.UnitCost (quantityOf price currency))
                    }
                ]
        }

symbol :: Stock -> Text
symbol stock = case stock of Alpha -> "ALPHA"; Beta -> "BETA"

stockAccount, dividendsAccount, gainsAccount :: Stock -> Text
stockAccount stock = "assets:broker:" <> Text.toLower (symbol stock)
dividendsAccount stock = "income:dividends:" <> Text.toLower (symbol stock)
gainsAccount stock = "income:realised:" <> Text.toLower (symbol stock)

bank, brokerCashAccount, depositAccount, interestAccount, feesAccount :: Text
bank = "assets:bank"
brokerCashAccount = "assets:broker:cash"
depositAccount = "assets:fd"
interestAccount = "income:interest"
feesAccount = "expenses:brokerage"

accountTypes :: Map.Map Text Hledger.AccountType
accountTypes =
    Map.fromList
        [ ("assets", Hledger.Asset)
        , (bank, Hledger.Cash)
        , (brokerCashAccount, Hledger.Cash)
        , ("income", Hledger.Revenue)
        , ("income:realised", Hledger.Gain)
        , ("expenses", Hledger.Expense)
        ]

assetClasses :: AssetClassMappings
assetClasses =
    valid . mkAssetClassMappings $
        [ AssetClassMapping Equity (asset "assets:broker" :| [asset "assets:vault"]) Nothing
        , AssetClassMapping Debt (asset depositAccount :| []) Nothing
        ]

mappings :: InvestmentMappings
mappings =
    valid . mkInvestmentMappings $
        [ InvestmentMapping
            { assetAccount = asset (stockAccount stock)
            , performanceAccounts =
                [ performance (dividendsAccount stock) Dividend
                , performance (gainsAccount stock) RealisedGain
                ]
            }
        | stock <- [minBound .. maxBound]
        ]
            <> [ InvestmentMapping (asset "assets:broker") [performance feesAccount Fee]
               , InvestmentMapping (asset depositAccount) [performance interestAccount Interest]
               ]
  where
    performance name role = PerformanceAccount{account = valid (mkAccountName name), role}

asset :: Text -> AssetAccount
asset = valid . mkAssetAccount

valid :: Either Text value -> value
valid = either (error . Text.unpack) id
