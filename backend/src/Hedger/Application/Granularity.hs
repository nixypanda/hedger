module Hedger.Application.Granularity (
    Granularity (..),
    cadenceFor,
) where

import Hedger.Domain.Period (Cadence (..), MonthOfYear)

-- | What a client may ask for. When a year starts is the ledger's own setting.
data Granularity
    = Monthly
    | Yearly
    deriving stock (Eq, Show)

cadenceFor :: MonthOfYear -> Granularity -> Cadence
cadenceFor fiscalStart = \case
    Monthly -> EveryMonth
    Yearly -> EveryFiscalYear fiscalStart
