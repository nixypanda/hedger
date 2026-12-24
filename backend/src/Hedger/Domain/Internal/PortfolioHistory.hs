{- | One pass over the ledger that produces every dated figure of the investment
portfolio. A summary of any account on any day is read from its result.

For each transaction, moves between accounts of the portfolio are matched first. The
units left over leave or join their positions. Whatever then keeps the transaction
from balancing is a gain, a cost or an exchange difference, and is shared out.
-}
module Hedger.Domain.Internal.PortfolioHistory (
    PortfolioHistory,
    AccountDay (..),
    Figures (..),
    portfolioHistory,
    isInvestmentAccount,
) where

import Data.Bifunctor (second)
import Data.Decimal (Decimal)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (Day)

import Hledger.Data.Amount qualified as HledgerAmount
import Hledger.Data.Posting qualified as HledgerPosting
import Hledger.Data.Types qualified as Hledger

import Hedger.Domain.Account (negligibleIn)
import Hedger.Domain.Internal.Position (
    Departure (..),
    Position (..),
    PositionKind (..),
    Stake (..),
    WrittenCost,
    adjustCost,
    arrive,
    basis,
    depart,
    emptyPosition,
    scaleWritten,
    unclearCurrency,
    writtenIn,
 )
import Hedger.Domain.Internal.Worth (
    Unknown (SoldShort),
    Valuer (..),
    Worth,
    amountWorth,
    apportion,
    distribute,
    fraction,
    knownWorth,
    lesserWorth,
    limitPlaces,
    minusWorth,
    negateWorth,
    scaleWorth,
    statedBasis,
    writtenCost,
 )
import Hedger.Domain.Investment (accountWithin)
import Hedger.Domain.Investment qualified as Investment
import Hedger.Domain.Snapshot (
    Snapshot (..),
    accountTypeOf,
    hasOwnPostingDates,
    isCurrency,
    postedOn,
 )

{- | By the account that owns the figures. No account owns a gain that is booked on an
unmapped account without selling anything.
-}
type PortfolioHistory = Map (Maybe Text) (Map Day AccountDay)

data AccountDay = AccountDay
    { closing :: !Figures
    , moneyMoved :: !Worth
    -- ^ Money taken out that day less money put in.
    }

{- | Running totals up to a day. The realised gain needs no total of its own: it is
the money taken out that neither income, fees nor the remaining basis explain.
-}
data Figures = Figures
    { held :: !(Map Text Decimal)
    , cost :: !Worth
    , retained :: !Worth
    , income :: !Worth
    , fees :: !Worth
    , moneyOut :: !Worth
    , uncountedIncome :: !(Set Text)
    -- ^ Accounts whose credits count as money put in, for want of a mapping.
    , presumedGains :: !(Set Text)
    -- ^ Unmapped income accounts that are taken to book the gain of a sale.
    }

instance Semigroup Figures where
    left <> right =
        Figures
            { held = Map.unionWith (+) left.held right.held
            , cost = left.cost <> right.cost
            , retained = left.retained <> right.retained
            , income = left.income <> right.income
            , fees = left.fees <> right.fees
            , moneyOut = left.moneyOut <> right.moneyOut
            , uncountedIncome = left.uncountedIncome <> right.uncountedIncome
            , presumedGains = left.presumedGains <> right.presumedGains
            }

instance Monoid Figures where
    mempty = Figures Map.empty mempty mempty mempty mempty mempty Set.empty Set.empty

-- | What a posting to an account means to the portfolio.
data Place
    = InPortfolio
    | EarnedBy Text
    | ChargedTo Text
    | BookedGain (Maybe Text)
    | UnmappedIncome
    | Elsewhere
    | Disregarded
    deriving stock (Eq)

data Leg = Leg
    { account :: Text
    , place :: Place
    , commodity :: Text
    , quantity :: Decimal
    , worth :: Worth
    , paid :: Maybe (Text, Decimal)
    , basisWritten :: Maybe (Text, Decimal)
    }

data Entry = Entry
    { day :: Day
    , inside :: [Leg]
    , outside :: [Leg]
    , fromNowhere :: Worth
    -- ^ What unbalanced virtual postings put into the portfolio.
    }

type PositionKey = (Text, Text)

data Sweep = Sweep
    { positions :: !(Map PositionKey Position)
    , running :: !(Map (Maybe Text) Figures)
    , touched :: !(Set (Maybe Text))
    }

data Portfolio = Portfolio
    { valuer :: Valuer
    , dustOf :: Text -> Decimal
    , isMapped :: Text -> Bool
    , isMoney :: Text -> Bool
    }

-- | Later entries are left out; the valuer decides which prices are known.
portfolioHistory ::
    Snapshot ->
    Day ->
    Investment.AssetClassMappings ->
    Investment.InvestmentMappings ->
    Valuer ->
    PortfolioHistory
portfolioHistory snapshot asOfDay assetClasses mappings valuer =
    fmap (Map.fromDistinctAscList . reverse) finalDays
  where
    portfolio =
        Portfolio
            { valuer
            , dustOf = \commodity ->
                fromMaybe (negligibleIn snapshot commodity) (Map.lookup commodity dust)
            , isMapped = \account -> isJust (Investment.mappingForAccount account mappings)
            , isMoney = isCurrency snapshot
            }
    dust =
        Map.fromSet
            (negligibleIn snapshot)
            ( Set.fromList
                [ leg.commodity
                | entry <- entries
                , leg <- entry.inside
                ]
            )
    placeOf = placesOf snapshot assetClasses mappings
    entries =
        [ entry
        | transaction <- snapshot.transactions
        , Just entry <- [entryFrom snapshot placeOf valuer transaction]
        , entry.day <= asOfDay
        ]
    -- The sort is stable, so entries of one day stay in journal order.
    entryDays =
        [ (NonEmpty.head group).day `seq` ((NonEmpty.head group).day, NonEmpty.toList group)
        | group <-
            NonEmpty.groupBy (\left right -> left.day == right.day) (List.sortOn (.day) entries)
        ]
    (_, finalDays) =
        List.foldl'
            closeDay
            (Sweep Map.empty Map.empty Set.empty, Map.empty)
            entryDays
    closeDay (sweep, days) (day, dayEntries) =
        let after = applyDay portfolio sweep{touched = Set.empty} dayEntries
         in (after, List.foldl' (record day after) days after.touched)
    record day sweep days owner =
        let closing = Map.findWithDefault mempty owner sweep.running
            earlier = Map.findWithDefault [] owner days
            before = maybe mempty ((.closing.moneyOut) . snd) (listToMaybe earlier)
            accountDay = AccountDay{closing, moneyMoved = closing.moneyOut `minusWorth` before}
         in Map.insert owner ((day, accountDay) : earlier) days

{- | Entries in journal order, except that one which takes out more than is held waits
for the others of its day: a journal may list a sale before the purchase.
-}
applyDay :: Portfolio -> Sweep -> [Entry] -> Sweep
applyDay portfolio = go []
  where
    go [] sweep [] = sweep
    go waiting sweep [] =
        case break (not . exceedsHoldings portfolio sweep) (reverse waiting) of
            (blocked, possible : rest) ->
                go (reverse blocked) (applyEntry portfolio sweep possible) rest
            (blocked, []) -> List.foldl' (applyEntry portfolio) sweep blocked
    go waiting sweep (entry : rest)
        | exceedsHoldings portfolio sweep entry = go (entry : waiting) sweep rest
        | otherwise = go waiting (applyEntry portfolio sweep entry) rest

exceedsHoldings :: Portfolio -> Sweep -> Entry -> Bool
exceedsHoldings portfolio sweep entry =
    any exceeds . Map.toList $
        Map.fromListWith (+) [(keyOf leg, leg.quantity) | leg <- entry.inside]
  where
    exceeds (key@(_, commodity), change) =
        change < 0
            && commodity /= portfolio.valuer.target
            && maybe 0 (.quantity) (Map.lookup key sweep.positions) + change
                <= negate (portfolio.dustOf commodity)

keyOf :: Leg -> PositionKey
keyOf leg = (leg.account, leg.commodity)

-- * One transaction

applyEntry :: Portfolio -> Sweep -> Entry -> Sweep
applyEntry portfolio sweep entry
    | Just key <- restatedPosition portfolio entry
    , Just position <- Map.lookup key sweep.positions
    , let restated = position.quantity + sum (fmap (.quantity) entry.inside)
    , restated >= portfolio.dustOf (snd key) =
        setPosition key Position{quantity = restated, stake = position.stake} mempty sweep
    | otherwise =
        creditOwners
            . notePresumedGains (fmap (.account) gainsByName) sold
            . noteUnmappedIncome portfolio entry unmapped arriving
            . correct
            . flip (List.foldl' (receive portfolio)) (withRetained earned arriving)
            . flip (List.foldl' (release portfolio (statedCostOf bookedAsGain sold))) departing
            $ List.foldl' (applyMove portfolio) sweep moves
  where
    target = portfolio.valuer.target
    isHolding leg = leg.commodity /= target
    bookedAsGain = [(owner, leg) | leg <- entry.outside, BookedGain owner <- [leg.place]]
    (moves, departing, arriving) = matchMoves (not (null bookedAsGain)) entry.inside
    -- Few journals declare their gain accounts, so income next to a plain sale is taken
    -- for one. That is a guess, too weak to read a price in the sale as its cost.
    isPlainSale = not (null sold) && all (portfolio.isMoney . (.commodity)) bought
    (gainsByName, unmapped)
        | isPlainSale = (unmappedLegs, [])
        | otherwise = ([], unmappedLegs)
    unmappedLegs = filter ((== UnmappedIncome) . (.place)) entry.outside
    booked = bookedAsGain <> fmap (Nothing,) gainsByName
    sold = filter isHolding departing
    bought = filter isHolding arriving
    credited leg = negateWorth leg.worth
    -- A gain without a sale is income, such as a fund's capital gain distribution.
    incomes =
        [(Just owner, credited leg) | leg <- entry.outside, EarnedBy owner <- [leg.place]]
            <> [(owner, credited leg) | null sold, (owner, leg) <- booked]
    charges = [(Just owner, leg.worth) | leg <- entry.outside, ChargedTo owner <- [leg.place]]
    earned = foldMap snd incomes
    movedOutside =
        foldMap (.worth) (unmapped <> filter ((== Elsewhere) . (.place)) entry.outside)
            `minusWorth` entry.fromNowhere
    leftover =
        mconcat
            [ movedOutside
            , foldMap (.worth) (departing <> arriving)
            , negateWorth earned
            , foldMap snd charges
            ]
    ownGains =
        [ share
        | (Just owner, leg) <- booked
        , share <- distribute (credited leg) (byWorth (soldBy owner))
        ]
    soldBy owner = filter ((owner `accountWithin`) . (.account)) sold
    sharedGain = distribute (leftover `minusWorth` foldMap snd ownGains) (byWorth sold)
    correct state
        | not (null sold) =
            List.foldl'
                (\current (leg, gain) -> addMoneyOut leg gain current)
                state
                (ownGains <> sharedGain)
        | not (null bought) = List.foldl' lowerCost state (distribute leftover (byWorth bought))
        | otherwise = state
    lowerCost state (leg, amount) =
        addMoneyOut leg amount $
            changePosition
                (keyOf leg)
                ( \position ->
                    if abs position.quantity < portfolio.dustOf leg.commodity
                        then position
                        else adjustCost leg.quantity (negateWorth amount) position
                )
                mempty
                state
    explained = not (null sold && null bought)
    correctedIncomes
        | explained = incomes
        | otherwise = addShares leftover incomes
    correctedCharges
        | explained || not (null incomes) = charges
        | otherwise = addShares (negateWorth leftover) charges
    creditOwners state =
        flip (List.foldl' charge) correctedCharges $
            List.foldl' credit state correctedIncomes
    credit state (owner, amount) =
        List.foldl'
            ( \current (account, share) ->
                own account mempty{income = share, moneyOut = share} current
            )
            state
            (sharedAmong owner [arriving] amount)
    payers =
        [ filter (not . isMoneyLeg) departing
        , filter (not . isMoneyLeg) arriving
        , filter isMoneyLeg departing
        , filter isMoneyLeg arriving
        ]
    isMoneyLeg = portfolio.isMoney . (.commodity)
    charge state (owner, amount) =
        List.foldl'
            ( \current (account, share) ->
                own account mempty{fees = share, moneyOut = negateWorth share} current
            )
            state
            (sharedAmong owner payers amount)

addShares :: Worth -> [(owner, Worth)] -> [(owner, Worth)]
addShares correction amounts =
    zipWith
        (\(owner, amount) (_, share) -> (owner, amount <> share))
        amounts
        (distribute correction [(owner, sizeOf amount) | (owner, amount) <- amounts])
  where
    sizeOf = maybe 1 abs . knownWorth

{- | Income mapped to a parent account belongs to the accounts below it that received
it, and a fee to the holding traded, else to the money that moved. These candidates come
in order of preference. Without any, the amount stays with the mapped account.
-}
sharedAmong :: Maybe Text -> [[Leg]] -> Worth -> [(Maybe Text, Worth)]
sharedAmong Nothing _ amount = [(Nothing, amount)]
sharedAmong (Just owner) candidates amount =
    case filter (not . null) (fmap (filter ((owner `accountWithin`) . (.account))) candidates) of
        [] -> [(Just owner, amount)]
        below : _ ->
            [(Just leg.account, share) | (leg, share) <- distribute amount (byWorth below)]

{- | Weights for sharing an amount. Units of unknown worth are what the amount is there
to explain, so they come before the others.
-}
byWorth :: [Leg] -> [(Leg, Decimal)]
byWorth legs =
    case filter (not . isJust . knownWorth . (.worth)) legs of
        [] -> [(leg, maybe 0 abs (knownWorth leg.worth)) | leg <- legs]
        unvalued -> [(leg, abs leg.quantity) | leg <- unvalued]

{- | A split or consolidation written as all units out and the new number in. Whatever
prices are written, no money changed hands.
-}
restatedPosition :: Portfolio -> Entry -> Maybe PositionKey
restatedPosition portfolio entry =
    case entry.inside of
        first : rest
            | null entry.outside
            , entry.fromNowhere == mempty
            , first.commodity /= portfolio.valuer.target
            , all ((== keyOf first) . keyOf) rest
            , any ((> 0) . (.quantity)) entry.inside
            , any ((< 0) . (.quantity)) entry.inside ->
                Just (keyOf first)
        _ -> Nothing

{- | The cost a sale states. One in braces always does. A price does when the gain is
booked for that holding, since the gain then makes up the difference to the proceeds.
-}
statedCostOf :: [(Maybe Text, Leg)] -> [Leg] -> Leg -> Maybe (Text, Decimal)
statedCostOf booked sold leg =
    case leg.basisWritten of
        Just stated -> Just stated
        Nothing
            | any (isBookedFor . fst) booked -> leg.paid
            | otherwise -> Nothing
  where
    isBookedFor = maybe onlyOneSold (`accountWithin` leg.account)
    onlyOneSold = Set.size (Set.fromList (fmap keyOf sold)) == 1

{- | A mapped account may well be paid into from other income, such as a salary. Beside
a sale, though, the income is likely to be its gain.
-}
noteUnmappedIncome :: Portfolio -> Entry -> [Leg] -> [Leg] -> Sweep -> Sweep
noteUnmappedIncome portfolio entry unmapped arriving sweep
    | Set.null sources = sweep
    | otherwise =
        List.foldl'
            (\state account -> own (Just account) mempty{uncountedIncome = sources} state)
            sweep
            (Set.fromList (paidInto <> soldFrom))
  where
    sources = Set.fromList [leg.account | leg <- unmapped, leg.quantity < 0]
    paidInto = filter (not . portfolio.isMapped) (fmap (.account) arriving)
    soldFrom =
        [ leg.account
        | leg <- entry.inside
        , leg.quantity < 0
        , not (portfolio.isMoney leg.commodity)
        ]

notePresumedGains :: [Text] -> [Leg] -> Sweep -> Sweep
notePresumedGains accounts sold sweep
    | null accounts = sweep
    | otherwise = List.foldl' note sweep (Set.fromList (fmap (.account) sold))
  where
    note state account = own (Just account) mempty{presumedGains = Set.fromList accounts} state

-- * Moves within the portfolio

-- | Units that change places, taken from and given to these legs.
data Move = Move
    { sources :: [(Leg, Decimal)]
    , destinations :: [(Leg, Decimal)]
    , size :: Decimal
    }

{- | Pairs opposite quantities of a commodity, and returns what is left on either side.
Units sold and bought again in one place are paired too, unless a gain is booked:
then the entry says that they were sold.
-}
matchMoves :: Bool -> [Leg] -> ([Move], [Leg], [Leg])
matchMoves booksGain legs
    | all ((> 0) . (.quantity)) legs = ([], [], legs)
    | all ((< 0) . (.quantity)) legs = ([], legs, [])
    | otherwise = foldMap matchCommodity (groupOn (.commodity) legs)
  where
    matchCommodity group =
        let (tradedInPlace, others) = List.partition (any tradesBothWays) (groupOn (.account) group)
            tradesBothWays leg = any (opposes leg) (filter ((== leg.account) . (.account)) group)
            opposes left right = signum left.quantity /= signum right.quantity
            matchedInPlace = fmap (uncurry pair . sides) tradedInPlace
            (within, leavingPlace, joiningPlace) = mconcat matchedInPlace
            (leaving, joining) = sides (concat others)
            (across, stillLeaving, stillJoining)
                | booksGain = pair leaving joining
                | otherwise = pair (leaving <> leavingPlace) (joining <> joiningPlace)
         in if booksGain
                then
                    let (soldInPlace, boughtInPlace) = sides (concat tradedInPlace)
                     in (across, stillLeaving <> soldInPlace, stillJoining <> boughtInPlace)
                else (within <> across, stillLeaving, stillJoining)
    sides = List.partition ((< 0) . (.quantity))

groupOn :: (Ord key) => (value -> key) -> [value] -> [[value]]
groupOn key values =
    Map.elems (Map.fromListWith (flip (<>)) [(key value, [value]) | value <- values])

pair :: [Leg] -> [Leg] -> ([Move], [Leg], [Leg])
pair leaving joining
    | size == 0 = ([], leaving, joining)
    | otherwise =
        ( [Move{sources, destinations, size}]
        , mapMaybe (uncurry remainder) sources
        , mapMaybe (uncurry remainder) destinations
        )
  where
    size = min (total leaving) (total joining)
    total = sum . fmap (abs . (.quantity))
    sources = paired leaving
    destinations = paired joining
    paired legs
        | total legs == size = [(leg, abs leg.quantity) | leg <- legs]
        | otherwise = apportion size [(leg, abs leg.quantity) | leg <- legs]

-- | The part of a leg that did not move.
remainder :: Leg -> Decimal -> Maybe Leg
remainder leg moved
    | left == 0 = Nothing
    | moved == 0 = Just leg
    | otherwise =
        Just
            leg
                { quantity = left
                , worth = scaleWorth share leg.worth
                , paid = second scaled <$> leg.paid
                , basisWritten = second scaled <$> leg.basisWritten
                }
  where
    left = leg.quantity - signum leg.quantity * moved
    share = fraction left leg.quantity
    scaled = limitPlaces . (share *)

applyMove :: Portfolio -> Sweep -> Move -> Sweep
applyMove portfolio before move =
    List.foldl' settle released (zip3 move.destinations costs retaineds)
  where
    (released, stake) = List.foldl' takeFrom (before, mempty) move.sources
    takeFrom (sweep, taken) (leg, units) =
        let key = keyOf leg
            departure = Departure{units, statedCost = partOf units leg <$> leg.basisWritten}
            (removed, position) =
                depart (kindOf portfolio key) departure (positionAt key sweep)
         in (setPosition key position (basis removed) sweep, taken <> removed)
    partOf units leg = second (limitPlaces . (fraction units (abs leg.quantity) *))
    weights = [(leg, units) | (leg, units) <- move.destinations]
    costs = snd <$> distribute stake.cost weights
    retaineds = snd <$> distribute stake.retained weights
    settle sweep ((leg, units), cost, retained) =
        let key = keyOf leg
            arriving =
                Stake
                    { cost
                    , retained
                    , written = scaleWritten (fraction units move.size) stake.written
                    }
            position = arrive (kindOf portfolio key) units arriving (positionAt key sweep)
         in setPosition key position (negateWorth (basis arriving)) sweep

-- * Units leaving and joining the portfolio

release :: Portfolio -> (Leg -> Maybe (Text, Decimal)) -> Sweep -> Leg -> Sweep
release portfolio statedCost sweep leg =
    setPosition key position (negateWorth leg.worth) sweep
  where
    key = keyOf leg
    departure = Departure{units = abs leg.quantity, statedCost = statedCost leg}
    (_, position) = depart (kindOf portfolio key) departure (positionAt key sweep)

receive :: Portfolio -> Sweep -> (Leg, Worth) -> Sweep
receive portfolio sweep (leg, retained) =
    setPosition key position (negateWorth leg.worth) sweep
  where
    key = keyOf leg
    arriving =
        Stake{cost = leg.worth `minusWorth` retained, retained, written = writtenFor portfolio leg}
    position = arrive (kindOf portfolio key) leg.quantity arriving (positionAt key sweep)

writtenFor :: Portfolio -> Leg -> WrittenCost
writtenFor portfolio leg =
    case (leg.paid, knownWorth leg.worth) of
        (Just (currency, amount), _) -> writtenIn currency amount
        (Nothing, Just amount) -> writtenIn portfolio.valuer.target amount
        (Nothing, Nothing) -> unclearCurrency

{- | The part of each arrival that the same transaction's income pays for. It is income
left in the portfolio, not a purchase.
-}
withRetained :: Worth -> [Leg] -> [(Leg, Worth)]
withRetained earned arriving
    | matched == total = [(leg, leg.worth) | leg <- arriving]
    | matched == mempty = [(leg, mempty) | leg <- arriving]
    | otherwise = distribute matched [(leg, maybe 1 abs (knownWorth leg.worth)) | leg <- arriving]
  where
    total = foldMap (.worth) arriving
    matched = negateWorth (lesserWorth (negateWorth (lesserWorth earned total)) mempty)

-- * Bookkeeping

kindOf :: Portfolio -> PositionKey -> PositionKind
kindOf portfolio (account, commodity)
    | commodity == portfolio.valuer.target = DisplayMoney
    | otherwise = Holding (portfolio.dustOf commodity) (SoldShort account commodity)

positionAt :: PositionKey -> Sweep -> Position
positionAt key sweep = Map.findWithDefault emptyPosition key sweep.positions

changePosition :: PositionKey -> (Position -> Position) -> Worth -> Sweep -> Sweep
changePosition key change moneyOut sweep =
    setPosition key (change (positionAt key sweep)) moneyOut sweep

-- | Store a position, and add its change and the money it released to its account.
setPosition :: PositionKey -> Position -> Worth -> Sweep -> Sweep
setPosition key@(account, commodity) position moneyOut sweep =
    own
        (Just account)
        mempty
            { held = Map.singleton commodity (position.quantity - before.quantity)
            , cost = position.stake.cost `minusWorth` before.stake.cost
            , retained = position.stake.retained `minusWorth` before.stake.retained
            , moneyOut
            }
        sweep{positions = Map.insert key position sweep.positions}
  where
    before = positionAt key sweep

addMoneyOut :: Leg -> Worth -> Sweep -> Sweep
addMoneyOut leg amount = own (Just leg.account) mempty{moneyOut = amount}

own :: Maybe Text -> Figures -> Sweep -> Sweep
own owner change sweep =
    sweep
        { running = Map.insertWith (flip (<>)) owner change sweep.running
        , touched = Set.insert owner sweep.touched
        }

-- * Reading transactions

entryFrom :: Snapshot -> (Text -> Place) -> Valuer -> Hledger.Transaction -> Maybe Entry
entryFrom snapshot placeOf valuer transaction
    | any concernsPortfolio placed =
        Just
            Entry
                { day
                , inside = legsWhere (== InPortfolio)
                , outside = legsWhere (/= InPortfolio)
                , fromNowhere =
                    foldMap
                        (.worth)
                        [ leg
                        | (posting, InPortfolio) <- placed
                        , isUnbalanced posting
                        , leg <- legsOf (posting, InPortfolio)
                        ]
                }
    | otherwise = Nothing
  where
    placed =
        [ (posting, place)
        | posting <- transaction.tpostings
        , let place = placeOf posting.paccount
        , place /= Disregarded
        , place == InPortfolio || not (isUnbalanced posting)
        ]
    concernsPortfolio (_, place) =
        case place of
            InPortfolio -> True
            EarnedBy _ -> True
            ChargedTo _ -> True
            _ -> False
    isUnbalanced posting = posting.ptype == Hledger.VirtualPosting
    day
        | hasOwnPostingDates snapshot transaction =
            List.foldl' min firstDay (postedOn transaction . fst <$> datedBy)
        | otherwise = transaction.tdate
    datedBy =
        case filter ((== InPortfolio) . snd) placed of
            [] -> placed
            insidePostings -> insidePostings
    firstDay = maybe transaction.tdate (postedOn transaction . fst) (listToMaybe datedBy)
    legsWhere wanted = concatMap legsOf (filter (wanted . snd) placed)
    costs = purchaseCosts snapshot transaction
    legsOf (posting, place) =
        [ Leg
            { account = posting.paccount
            , place
            , commodity = amount.acommodity
            , quantity = amount.aquantity
            , worth = amountWorth valuer day amount
            , paid = writtenCost amount
            , basisWritten = statedBasis amount
            }
        | amount <- costs posting
        , amount.aquantity /= 0
        ]

{- | A posting's amounts with their costs. In a purchase written without a price and
with the money first, hledger infers what the money cost in shares; it is the shares
that have a cost.
-}
purchaseCosts :: Snapshot -> Hledger.Transaction -> Hledger.Posting -> [Hledger.Amount]
purchaseCosts snapshot transaction
    | null inverted = amountsOf
    | otherwise = fmap turnRound . amountsOf
  where
    amountsOf posting = HledgerAmount.amountsRaw posting.pamount
    inverted =
        [ (money, bought)
        | posting <- transaction.tpostings
        , isJust posting.poriginal
        , all (null . (.acost)) (amountsOf (HledgerPosting.originalPosting posting))
        , money <- amountsOf posting
        , Just bought <- [costAmount money]
        , isInverted money bought
        ]
    isInverted money bought =
        isCurrency snapshot money.acommodity && not (isCurrency snapshot bought.acommodity)
    costAmount amount =
        amount.acost >>= \case
            Hledger.UnitCost unit ->
                Just unit{Hledger.aquantity = abs amount.aquantity * unit.aquantity}
            Hledger.TotalCost whole -> Just whole
    turnRound amount
        | Just bought <- costAmount amount
        , isInverted amount bought =
            amount{Hledger.acost = Nothing}
        | null amount.acost
        , Just (money, bought) <-
            List.find ((== amount.acommodity) . (.acommodity) . snd) inverted =
            amount
                { Hledger.acost =
                    Just . Hledger.TotalCost $
                        money
                            { Hledger.aquantity =
                                limitPlaces
                                    ( abs money.aquantity
                                        * fraction (abs amount.aquantity) (abs bought.aquantity)
                                    )
                            , Hledger.acost = Nothing
                            }
                }
        | otherwise = amount

placesOf ::
    Snapshot ->
    Investment.AssetClassMappings ->
    Investment.InvestmentMappings ->
    Text ->
    Place
placesOf snapshot assetClasses mappings =
    \account -> fromMaybe (classify account) (Map.lookup account known)
  where
    known =
        Map.fromSet
            classify
            ( Set.fromList
                [ posting.paccount
                | transaction <- snapshot.transactions
                , posting <- transaction.tpostings
                ]
            )
    mapped =
        [ (Investment.accountNameText performance.account, performance.role, owner)
        | mapping <- Investment.mappingsForScope "" mappings
        , let owner = Investment.assetAccountText mapping.assetAccount
        , Investment.assetClassScopeOverlaps owner assetClasses
        , performance <- mapping.performanceAccounts
        ]
    classify account
        | accountType == Just Hledger.Conversion = Disregarded
        | isInvestmentAccount snapshot assetClasses account = InPortfolio
        | otherwise =
            case List.find (\(prefix, _, _) -> prefix `accountWithin` account) mapped of
                Just (_, Investment.RealisedGain, owner) -> BookedGain (Just owner)
                Just (_, Investment.Fee, owner) -> ChargedTo owner
                Just (_, _, owner)
                    | accountType == Just Hledger.Gain -> BookedGain (Just owner)
                    | otherwise -> EarnedBy owner
                Nothing
                    | accountType == Just Hledger.Gain -> BookedGain Nothing
                    | accountType == Just Hledger.Revenue -> UnmappedIncome
                    | otherwise -> Elsewhere
      where
        accountType = accountTypeOf snapshot account

-- | The configured asset classes decide what the portfolio is.
isInvestmentAccount :: Snapshot -> Investment.AssetClassMappings -> Text -> Bool
isInvestmentAccount snapshot assetClasses account =
    Investment.isAssetClassAccount account assetClasses
        && accountTypeOf snapshot account `elem` fmap Just [Hledger.Asset, Hledger.Cash]
