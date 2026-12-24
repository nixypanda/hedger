{- | What an amount is worth in the display commodity, on the day it changed hands.

A commodity without a price then is worth an unknown amount, but not an arbitrary
one: ten unpriced units moved out of an account and into another still cancel. So
the unpriced quantities are carried along, and an amount is unknown only while some
of them remain.
-}
module Hedger.Domain.Internal.Worth (
    Worth,
    Unknown (..),
    knownWorth,
    knownAs,
    unknownAs,
    unknownsIn,
    negateWorth,
    minusWorth,
    scaleWorth,
    lesserWorth,
    distribute,
    apportion,
    Valuer (..),
    mkValuer,
    amountWorth,
    postingWorth,
    writtenCost,
    statedBasis,
    fraction,
    limitPlaces,
) where

import Control.Applicative ((<|>))
import Data.Decimal (Decimal, decimalPlaces, realFracToDecimal, roundTo)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time (Day)
import Data.Word (Word8)

import Hledger.Data.Amount qualified as HledgerAmount
import Hledger.Data.Types qualified as Hledger
import Hledger.Data.Valuation qualified as HledgerValuation

import Hedger.Domain.Snapshot (Snapshot (..))

-- * Amounts of worth

data Worth = Worth
    { known :: !Decimal
    , unknown :: !(Map Unknown Decimal)
    -- ^ Never holds a zero.
    }
    deriving stock (Eq, Show)

data Unknown
    = -- | One unit of a commodity that has no price on that day.
      Unpriced Text Day
    | -- | What an account paid for units that its entries never brought in.
      SoldShort Text Text
    deriving stock (Eq, Ord, Show)

instance Semigroup Worth where
    left <> right
        | Map.null right.unknown = Worth total left.unknown
        | Map.null left.unknown = Worth total right.unknown
        | otherwise =
            Worth total (Map.filter remains (Map.unionWith (+) left.unknown right.unknown))
      where
        total = left.known + right.known
        remains quantity = abs quantity > 0.000000000001

instance Monoid Worth where
    mempty = knownAs 0

knownAs :: Decimal -> Worth
knownAs amount = Worth amount Map.empty

unknownAs :: Unknown -> Decimal -> Worth
unknownAs what quantity
    | quantity == 0 = mempty
    | otherwise = Worth 0 (Map.singleton what quantity)

knownWorth :: Worth -> Maybe Decimal
knownWorth worth
    | Map.null worth.unknown = Just worth.known
    | otherwise = Nothing

unknownsIn :: Worth -> Set Unknown
unknownsIn = Map.keysSet . (.unknown)

negateWorth :: Worth -> Worth
negateWorth worth = Worth (negate worth.known) (fmap negate worth.unknown)

minusWorth :: Worth -> Worth -> Worth
minusWorth left right = left <> negateWorth right

scaleWorth :: Decimal -> Worth -> Worth
scaleWorth factor worth
    | factor == 0 = mempty
    | factor == 1 = worth
    | otherwise =
        Worth
            (limitPlaces (factor * worth.known))
            (fmap (limitPlaces . (factor *)) worth.unknown)

{- | The lesser of two amounts. When their unknown parts leave that open, it is the
first one, which is then unknown or offset by an unknown.
-}
lesserWorth :: Worth -> Worth -> Worth
lesserWorth left right
    | excess.known >= 0 && all (> 0) excess.unknown = right
    | otherwise = left
  where
    excess = left `minusWorth` right

-- * Sharing and rounding

{- | Splits an amount in proportion to the weights. The last part takes what rounding
leaves, so that the parts add up exactly. Weights without a size share equally.
-}
distribute :: Worth -> [(key, Decimal)] -> [(key, Worth)]
distribute _ [] = []
distribute whole [(key, _)] = [(key, whole)]
distribute whole weighted = snd (List.mapAccumL share (whole, total) (zip [1 ..] weighted))
  where
    total = sum (fmap (abs . snd) weighted)
    count = length weighted
    share (remaining, remainingWeight) (index, (key, weight))
        | index == count = ((mempty, 0), (key, remaining))
        | otherwise =
            let part = scaleWorth (portion index remainingWeight weight) remaining
             in ((remaining `minusWorth` part, remainingWeight - abs weight), (key, part))
    portion :: Int -> Decimal -> Decimal -> Decimal
    portion index remainingWeight weight
        | total == 0 = fraction 1 (fromIntegral (count - index + 1))
        | otherwise = fraction (abs weight) remainingWeight

-- | The same for a number of units.
apportion :: Decimal -> [(key, Decimal)] -> [(key, Decimal)]
apportion whole = fmap (fmap (.known)) . distribute (knownAs whole)

{- | A quotient of amounts: zero over zero is zero, as is anything else over zero.
Dividing decimals directly would carry a repeating one to hundreds of places.
-}
fraction :: Decimal -> Decimal -> Decimal
fraction part whole
    | whole == 0 = 0
    | part == whole = 1
    | otherwise = realFracToDecimal places (toRational part / toRational whole)

limitPlaces :: Decimal -> Decimal
limitPlaces amount
    | decimalPlaces amount > places = roundTo places amount
    | otherwise = amount

-- | Enough for sums around 1e7 to stay within 1e-6 over any number of entries.
places :: Word8
places = 24

-- * Valuing amounts

data Valuer = Valuer
    { target :: Text
    , priceOn :: Day -> Text -> Maybe Decimal
    }

-- | Apply it once per snapshot and reuse the result: that shares hledger's price lookups.
mkValuer :: Snapshot -> Text -> Valuer
mkValuer snapshot target =
    Valuer
        { target
        , priceOn = \day commodity ->
            if commodity == target
                then Just 1
                else limitPlaces . snd <$> oracle (day, commodity, Just target)
        }
  where
    oracle = HledgerValuation.journalPriceOracle False snapshot.journal

{- | An amount in the display commodity is itself. Any other is worth what was written
as its cost, at that day's rate, else its own market price of that day.
-}
amountWorth :: Valuer -> Day -> Hledger.Amount -> Worth
amountWorth valuer day amount
    | amount.aquantity == 0 = mempty
    | amount.acommodity == valuer.target = knownAs amount.aquantity
    | otherwise =
        case writtenCost amount of
            Just (_, 0) -> mempty
            Just (currency, cost) ->
                fromMaybe
                    (unknownAs (Unpriced currency day) cost)
                    (priced currency cost <|> priced amount.acommodity amount.aquantity)
            Nothing ->
                fromMaybe
                    (unknownAs (Unpriced amount.acommodity day) amount.aquantity)
                    (priced amount.acommodity amount.aquantity)
  where
    priced commodity quantity =
        knownAs . limitPlaces . (quantity *) <$> valuer.priceOn day commodity

-- | The written cost of a whole amount, with the amount's sign.
writtenCost :: Hledger.Amount -> Maybe (Text, Decimal)
writtenCost amount =
    transacted <|> acquired
  where
    transacted =
        amount.acost >>= \case
            Hledger.UnitCost unit -> Just (total unit)
            Hledger.TotalCost whole ->
                Just (whole.acommodity, signum amount.aquantity * abs whole.aquantity)
    acquired = statedBasis amount
    total unit = (unit.acommodity, limitPlaces (amount.aquantity * abs unit.aquantity))

-- | What the units cost originally, where that is written in braces.
statedBasis :: Hledger.Amount -> Maybe (Text, Decimal)
statedBasis amount = do
    unit <- amount.acostbasis >>= (.cbCost)
    pure (unit.acommodity, limitPlaces (amount.aquantity * abs unit.aquantity))

postingWorth :: Valuer -> Day -> Hledger.Posting -> Worth
postingWorth valuer day posting =
    foldMap (amountWorth valuer day) (HledgerAmount.amountsRaw posting.pamount)
