module Hedger.Domain.Valuation (
    -- * Projecting amounts into a display commodity
    Conversion (..),
    valueMixedAt,
    exchangedValue,
    conversionFromMixed,
    requireComplete,
    foldMapConversion,
    complete,
    notApplicable,
    conversionValue,
    conversionMissing,
    completeDecimal,
    missingCommodities,
    ConversionWarning (..),
) where

import Data.Decimal (Decimal)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isNothing, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (Day)

import Hledger.Data.Amount qualified as HledgerAmount
import Hledger.Data.Journal qualified as HledgerJournal
import Hledger.Data.Types qualified as Hledger
import Hledger.Data.Valuation qualified as HledgerValuation

import Hedger.Domain.Account (negligibleQuantity)
import Hedger.Domain.Account qualified as Account
import Hedger.Domain.Snapshot (Snapshot (..))

{- | The outcome of projecting an amount into the display commodity.

'Converted' and 'PartlyConverted' carry a value; 'Unconverted' and
'NotApplicable' carry none. Only the constructors that recorded unconvertible
commodities carry a non-empty missing set, so "carries a value together with an
empty missing set" is a complete conversion by construction.
-}
data Conversion value
    = Converted value
    | PartlyConverted value (NonEmpty Text)
    | Unconverted (NonEmpty Text)
    | NotApplicable
    deriving stock (Show)

instance Functor Conversion where
    fmap change = \case
        Converted value -> Converted (change value)
        PartlyConverted value missing -> PartlyConverted (change value) missing
        Unconverted missing -> Unconverted missing
        NotApplicable -> NotApplicable

{- | The projected value, when there is one. Present for 'Converted' and
'PartlyConverted', absent otherwise.
-}
conversionValue :: Conversion value -> Maybe value
conversionValue = \case
    Converted value -> Just value
    PartlyConverted value _ -> Just value
    Unconverted _ -> Nothing
    NotApplicable -> Nothing

-- | The commodities that could not be converted.
conversionMissing :: Conversion value -> Set Text
conversionMissing = \case
    Converted _ -> Set.empty
    PartlyConverted _ missing -> Set.fromList (NonEmpty.toList missing)
    Unconverted missing -> Set.fromList (NonEmpty.toList missing)
    NotApplicable -> Set.empty

-- | Value a mixed amount into the display commodity as at a given date.
valueMixedAt :: Snapshot -> Text -> Day -> Hledger.MixedAmount -> Hledger.MixedAmount
valueMixedAt snapshot commodity day =
    Account.valueAt (Account.mkValuationContext snapshot.journal commodity day)

{- | Value what a flow exchanged on a day. A recorded cost is what was actually
paid, so it comes first; the market price of the commodity itself is the fallback
when the cost's own commodity cannot be converted. Apply it to a snapshot and
commodity once and reuse the result: that shares hledger's price lookups.
-}
exchangedValue :: Snapshot -> Text -> Day -> Hledger.MixedAmount -> Hledger.MixedAmount
exchangedValue snapshot commodity = \day exchanged ->
    if all isValued (HledgerAmount.amountsRaw exchanged)
        then exchanged
        else foldMap (valueOn day) (HledgerAmount.amountsRaw exchanged)
  where
    isValued amount = amount.acommodity == commodity && isNothing amount.acost
    oracle = HledgerValuation.journalPriceOracle False snapshot.journal
    styles = HledgerJournal.journalCommodityStyles snapshot.journal
    valueOn day amount
        | not (converted atCost) && converted atMarket = atMarket
        | otherwise = atCost
      where
        atCost = marketValue (HledgerAmount.amountCost amount)
        atMarket = marketValue (HledgerAmount.amountStripCost amount)
        marketValue =
            HledgerValuation.mixedAmountValueAtDate oracle styles (Just commodity) day
                . HledgerAmount.mixedAmount
    converted = all ((== commodity) . (.acommodity)) . HledgerAmount.amountsRaw

{- | Sum the display-commodity components of an already-valued amount, recording
any non-negligible foreign commodities as missing.
-}
conversionFromMixed :: Text -> Hledger.MixedAmount -> Conversion Decimal
conversionFromMixed commodity amount =
    case NonEmpty.nonEmpty (Set.toList missing) of
        Nothing -> Converted total
        Just uncoverted -> PartlyConverted total uncoverted
  where
    total = commodityQuantity commodity amount
    missing =
        Set.fromList
            [ item.acommodity
            | item <- projected
            , abs item.aquantity >= negligibleQuantity
            , item.acommodity /= commodity
            ]
    projected = HledgerAmount.amountsRaw amount

requireComplete :: Conversion value -> Conversion value
requireComplete = \case
    Converted value -> Converted value
    PartlyConverted _ missing -> Unconverted missing
    Unconverted missing -> Unconverted missing
    NotApplicable -> NotApplicable

foldMapConversion :: [Conversion value] -> Conversion [value]
foldMapConversion conversions =
    case NonEmpty.nonEmpty (Set.toList missing) of
        Nothing -> Converted values
        Just uncoverted -> PartlyConverted values uncoverted
  where
    missing = Set.unions (fmap conversionMissing conversions)
    values = mapMaybe conversionValue conversions

complete :: value -> Conversion value
complete = Converted

-- | This projection does not apply to the value; there is nothing to convert.
notApplicable :: Conversion value
notApplicable = NotApplicable

{- | The display-commodity total of an amount, or 'Nothing' if any non-negligible
component is in another commodity.
-}
completeDecimal :: Text -> Hledger.MixedAmount -> Maybe Decimal
completeDecimal commodity amount
    | Set.null missing = Just displayQuantity
    | otherwise = Nothing
  where
    projected =
        filter ((>= negligibleQuantity) . abs . (.aquantity)) (HledgerAmount.amountsRaw amount)
    missing = Set.fromList [item.acommodity | item <- projected, item.acommodity /= commodity]
    displayQuantity =
        sum
            [ item.aquantity
            | item <-
                HledgerAmount.amountsRaw
                    (HledgerAmount.filterMixedAmountByCommodity commodity amount)
            , abs item.aquantity >= negligibleQuantity
            ]

commodityQuantity :: Text -> Hledger.MixedAmount -> Decimal
commodityQuantity commodity =
    sum
        . fmap (.aquantity)
        . HledgerAmount.amountsRaw
        . HledgerAmount.filterMixedAmountByCommodity commodity

{- | A structured data-quality condition: the display-commodity conversion was
incomplete for these commodities. Rendering to prose is a boundary concern.
-}
newtype ConversionWarning
    = MissingConversion (NonEmpty Text)
    deriving stock (Eq, Show)

-- | The non-negligible commodities in an amount other than the display commodity.
missingCommodities :: Text -> Hledger.MixedAmount -> Set Text
missingCommodities commodity amount =
    Set.fromList
        [ item.acommodity
        | item <- HledgerAmount.amountsRaw amount
        , abs item.aquantity >= negligibleQuantity
        , item.acommodity /= commodity
        ]
