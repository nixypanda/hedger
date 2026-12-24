module Hedger.Domain.Account (
    DisplayDepth (..),
    ValuationContext,
    ValuationCompleteness (..),
    ValuedBalances (directBalance, subtreeBalance, completeness),
    atDepth,
    displayDepthValue,
    mkValuationContext,
    negligibleIn,
    negligibleQuantity,
    parseDisplayDepth,
    valueAt,
    valueBalances,
    valuationCompleteness,
) where

import Data.Decimal (Decimal, DecimalRaw (Decimal))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (Day)

import Hledger.Data.AccountName qualified as HledgerAccountName
import Hledger.Data.Amount qualified as HledgerAmount
import Hledger.Data.Journal qualified as HledgerJournal
import Hledger.Data.Types qualified as Hledger
import Hledger.Data.Valuation qualified as HledgerValuation

import Hedger.Domain.Internal.Account
import Hedger.Domain.Snapshot (Snapshot (..))

-- | Collapse an account path to the first @depth@ components.
atDepth :: DisplayDepth -> Text -> Text
atDepth depth =
    HledgerAccountName.clipAccountName (Hledger.DepthSpec (Just (displayDepthValue depth)) [])

data ValuationCompleteness
    = Complete
    | Partial
    | Unavailable
    deriving stock (Eq, Show)

data ValuedBalances = ValuedBalances
    { directBalance :: Hledger.MixedAmount
    , subtreeBalance :: Hledger.MixedAmount
    , completeness :: ValuationCompleteness
    }

data ValuationContext = ValuationContext
    { targetCommodity :: Text
    , valueAtDate :: Hledger.MixedAmount -> Hledger.MixedAmount
    }

mkValuationContext :: Hledger.Journal -> Text -> Day -> ValuationContext
mkValuationContext journal targetCommodity valuationDate =
    ValuationContext
        { targetCommodity
        , valueAtDate =
            HledgerValuation.mixedAmountValueAtDate
                (HledgerValuation.journalPriceOracle False journal)
                (HledgerJournal.journalCommodityStyles journal)
                (Just targetCommodity)
                valuationDate
        }

valueBalances :: ValuationContext -> Hledger.MixedAmount -> Hledger.MixedAmount -> ValuedBalances
valueBalances context direct subtree =
    ValuedBalances
        { directBalance = valuedDirect
        , subtreeBalance = valuedSubtree
        , completeness =
            valuationCompleteness
                context.targetCommodity
                [valuedDirect, valuedSubtree]
        }
  where
    valuedDirect = context.valueAtDate direct
    valuedSubtree = context.valueAtDate subtree

valueAt :: ValuationContext -> Hledger.MixedAmount -> Hledger.MixedAmount
valueAt context = context.valueAtDate

-- | Quantities smaller than this are treated as rounding dust, not a real balance.
negligibleQuantity :: Decimal
negligibleQuantity = 0.000001

{- | The same for amounts of one commodity. Where the ledger writes it with more
decimals, as with bitcoin, only less than its smallest unit is dust.
-}
negligibleIn :: Snapshot -> Text -> Decimal
negligibleIn snapshot commodity =
    case Map.lookup commodity (HledgerJournal.journalCommodityStyles snapshot.journal) of
        Just Hledger.AmountStyle{asprecision = Hledger.Precision digits}
            | digits > 6 -> Decimal digits 1
        _ -> negligibleQuantity

-- | How much of these already-valued amounts reached the target commodity.
valuationCompleteness :: Text -> [Hledger.MixedAmount] -> ValuationCompleteness
valuationCompleteness target valued
    | all isTarget projected = Complete
    | any isTarget projected = Partial
    | otherwise = Unavailable
  where
    projected =
        filter
            ((>= negligibleQuantity) . abs . (.aquantity))
            (concatMap HledgerAmount.amountsRaw valued)
    isTarget amount = amount.acommodity == target
