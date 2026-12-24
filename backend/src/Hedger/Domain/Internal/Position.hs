{- | One pool per account and commodity: how much is held, what was paid for it, and
how much of it is income that was left in. There are no lots.
-}
module Hedger.Domain.Internal.Position (
    Position (..),
    emptyPosition,
    basis,
    WrittenCost,
    writtenIn,
    unclearCurrency,
    scaleWritten,
    Stake (..),
    PositionKind (..),
    Departure (..),
    depart,
    arrive,
    adjustCost,
) where

import Data.Decimal (Decimal)
import Data.Text (Text)

import Hedger.Domain.Internal.Worth (
    Unknown,
    Worth,
    fraction,
    knownAs,
    knownWorth,
    limitPlaces,
    minusWorth,
    scaleWorth,
    unknownAs,
 )

data Position = Position
    { quantity :: !Decimal
    , stake :: !Stake
    }

emptyPosition :: Position
emptyPosition = Position{quantity = 0, stake = mempty}

-- | What a number of units cost, and what they stand for.
data Stake = Stake
    { cost :: !Worth
    , retained :: !Worth
    , written :: !WrittenCost
    }

instance Semigroup Stake where
    left <> right =
        Stake
            { cost = left.cost <> right.cost
            , retained = left.retained <> right.retained
            , written = left.written <> right.written
            }

instance Monoid Stake where
    mempty = Stake{cost = mempty, retained = mempty, written = NothingWritten}

basis :: Stake -> Worth
basis stake = stake.cost <> stake.retained

{- | What the units cost as written, retained income included. A sale that states its
cost names it in this currency, whose exchange rate may have moved since.
-}
data WrittenCost
    = NothingWritten
    | Written Text Decimal
    | SeveralCurrencies

instance Semigroup WrittenCost where
    NothingWritten <> right = right
    left <> NothingWritten = left
    Written currency left <> Written other right
        | currency == other = Written currency (left + right)
    _ <> _ = SeveralCurrencies

instance Monoid WrittenCost where
    mempty = NothingWritten

-- | Free units, as in a split, may be written at a zero of no particular currency.
writtenIn :: Text -> Decimal -> WrittenCost
writtenIn currency amount
    | amount == 0 = NothingWritten
    | otherwise = Written currency amount

-- | For units whose price nobody wrote down or knows.
unclearCurrency :: WrittenCost
unclearCurrency = SeveralCurrencies

scaleWritten :: Decimal -> WrittenCost -> WrittenCost
scaleWritten share = \case
    Written currency amount -> Written currency (limitPlaces (share * amount))
    other -> other

scaleStake :: Decimal -> Stake -> Stake
scaleStake share stake =
    Stake
        { cost = scaleWorth share stake.cost
        , retained = scaleWorth share stake.retained
        , written = scaleWritten share stake.written
        }

withoutStake :: Stake -> Stake -> Stake
withoutStake whole part =
    Stake
        { cost = whole.cost `minusWorth` part.cost
        , retained = whole.retained `minusWorth` part.retained
        , written =
            case (whole.written, part.written) of
                (Written currency amount, Written _ removed) ->
                    Written currency (amount - removed)
                (left, _) -> left
        }

data PositionKind
    = -- | Money in the display commodity. It is worth its quantity, even when negative.
      DisplayMoney
    | {- | Less than this is rounding dust. The unknown is what units cost that leave
      without ever having come in.
      -}
      Holding Decimal Unknown

data Departure = Departure
    { units :: Decimal
    , statedCost :: Maybe (Text, Decimal)
    }

-- | Take units out, and with them their share of the stake.
depart :: PositionKind -> Departure -> Position -> (Stake, Position)
depart DisplayMoney departure position = (removed, after)
  where
    remaining = position.quantity - departure.units
    kept = scaleWorth (fraction remaining position.quantity) position.stake.retained
    after = money remaining kept
    removedRetained = position.stake.retained `minusWorth` after.stake.retained
    removed =
        Stake
            { cost = knownAs departure.units `minusWorth` removedRetained
            , retained = removedRetained
            , written = mempty
            }
depart (Holding dust soldShort) departure position
    | abs remaining < dust = (position.stake, Position{quantity = remaining, stake = mempty})
    | remaining < 0 =
        let missing = unknownAs soldShort 1
         in ( position.stake{cost = position.stake.cost <> missing}
            , Position
                { quantity = remaining
                , stake = mempty{cost = mempty `minusWorth` missing}
                }
            )
    | otherwise =
        let removed = scaleStake share position.stake
         in ( removed
            , Position{quantity = remaining, stake = position.stake `withoutStake` removed}
            )
  where
    remaining = position.quantity - departure.units
    share =
        case (departure.statedCost, position.stake.written) of
            (Just (currency, stated), Written paidIn paid)
                | currency == paidIn && paid > 0 -> min 1 (fraction (abs stated) paid)
            _ -> fraction departure.units position.quantity

{- | Units that arrive where more was taken out than held first replace what was missing.
Only the rest are held, at their own cost.
-}
arrive :: PositionKind -> Decimal -> Stake -> Position -> Position
arrive kind units arriving position =
    case kind of
        DisplayMoney -> money quantity stake.retained
        Holding dust _
            | abs quantity < dust -> Position{quantity, stake = mempty}
            | position.quantity <= negate dust && quantity > 0 ->
                Position{quantity, stake = scaleStake (fraction quantity units) arriving}
            | otherwise -> Position{quantity, stake}
  where
    quantity = position.quantity + units
    stake = position.stake <> arriving

-- | Correct what was paid for units that just arrived, as far as they are still held.
adjustCost :: Decimal -> Worth -> Position -> Position
adjustCost units correction position =
    position{stake = position.stake{cost = position.stake.cost <> scaleWorth share correction}}
  where
    share
        | position.quantity > 0 = min 1 (fraction position.quantity units)
        | otherwise = 1

{- | Cost and retained income always make up the balance. There is no income left in
an account that is overdrawn, nor more than its balance.
-}
money :: Decimal -> Worth -> Position
money quantity retained =
    Position
        { quantity
        , stake =
            Stake{cost = knownAs quantity `minusWorth` kept, retained = kept, written = mempty}
        }
  where
    kept
        | quantity <= 0 = mempty
        | Just amount <- knownWorth retained = knownAs (min quantity amount)
        | otherwise = retained
