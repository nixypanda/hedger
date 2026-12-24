module Hedger.Domain.Internal.InvestmentPerformance (
    -- * Value objects
    InvestmentCompleteness (..),
    InvestmentSummary,
    isInvested,
    summaryMarketValue,
    summaryPurchaseCost,
    summaryRetainedIncome,
    summaryGainLoss,
    summaryAttributedIncome,
    summaryRealisedGain,
    summaryFees,
    summaryNetContribution,
    summaryTotalProfit,
    summaryXirr,
    summaryWarnings,
    summaryCompleteness,
    InvestmentWarning (..),
    WarningKind (..),
    InvestmentRow (..),
    InvestmentPerformanceContext,

    -- * Performance calculation
    prepareInvestmentPerformance,
    summaryAtPrepared,
    summariesAtPrepared,
    summaryRowsAt,
    moneyFlowsAt,

    -- * Ledger policies and derivations
    validateScope,
    investmentAccountsAt,
    childrenOf,
    firstInvestmentDay,
    reportPeriods,
) where

import Data.Decimal (Decimal, decimalPlaces, normalizeDecimal, roundTo)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day)

import Hledger.Data.AccountName qualified as HledgerAccountName

import Hedger.Domain.Account (negligibleIn)
import Hedger.Domain.Error (AppError (..))
import Hedger.Domain.Internal.PortfolioHistory (
    AccountDay (..),
    Figures (..),
    PortfolioHistory,
    portfolioHistory,
 )
import Hedger.Domain.Internal.Worth (
    Unknown (..),
    Valuer (..),
    Worth,
    knownAs,
    knownWorth,
    minusWorth,
    mkValuer,
    unknownsIn,
 )
import Hedger.Domain.Investment (accountWithin)
import Hedger.Domain.Investment qualified as Investment
import Hedger.Domain.Period (
    Cadence (..),
    minimumMaybe,
    periodsBetween,
    reportPeriodEnd,
    reportPeriodKey,
    reportPeriodStart,
    takeLast,
 )
import Hedger.Domain.Snapshot (Snapshot, throughDay)
import Hedger.Domain.Xirr qualified as Xirr

data InvestmentCompleteness
    = Complete
    | Partial
    | Unavailable
    deriving stock (Eq, Show)

data InvestmentSummary
    = -- | Nothing in the scope ever held or earned anything.
      NeverInvested
    | Invested InvestmentFigures

-- | Each figure is withheld on its own when the ledger does not determine it.
data InvestmentFigures = InvestmentFigures
    { marketValue :: Maybe Decimal
    , purchaseCost :: Maybe Decimal
    , retainedIncome :: Maybe Decimal
    , unrealisedGain :: Maybe Decimal
    , attributedIncome :: Maybe Decimal
    , realisedGain :: Maybe Decimal
    , feesPaid :: Maybe Decimal
    , netContribution :: Maybe Decimal
    , totalProfit :: Maybe Decimal
    , annualReturn :: Maybe Decimal
    , warnings :: [InvestmentWarning]
    }

{- | A data-quality condition detected while computing an investment summary.
The wording shown to a user is a boundary concern; the domain only records the
structured fact.
-}
data InvestmentWarning = InvestmentWarning
    { kind :: WarningKind
    , account :: Maybe Text
    }
    deriving stock (Eq, Show)

-- | The kind of data-quality gap, carrying the commodity/symbol it concerns.
data WarningKind
    = -- | No display-commodity price for the symbol (display commodity, symbol).
      MissingPrice Text Text
    | {- | No price on or before the day of an earlier payment (display commodity,
      symbol, day).
      -}
      MissingPastPrice Text Text Day
    | -- | No complete acquisition cost for the symbol.
      MissingCost Text
    | -- | More of the symbol was taken out than the ledger ever brought in.
      SoldMoreThanHeld Text
    | -- | This income account is not mapped, so its credits count as money put in.
      UnmappedIncomeAccount Text
    | -- | This income account is not mapped, but taken to book the gain of a sale.
      UnmappedGainAccount Text
    | -- | Acquisition cost is in a foreign commodity (display commodity, symbol).
      ForeignCost Text Text
    | -- | The XIRR could not be resolved to a single, convergent rate.
      UnresolvedReturn
    deriving stock (Eq, Show)

isInvested :: InvestmentSummary -> Bool
isInvested = \case
    NeverInvested -> False
    Invested _ -> True

summaryFigure :: (InvestmentFigures -> Maybe Decimal) -> InvestmentSummary -> Maybe Decimal
summaryFigure figure = \case
    NeverInvested -> Nothing
    Invested figures -> figure figures

summaryMarketValue :: InvestmentSummary -> Maybe Decimal
summaryMarketValue = summaryFigure (.marketValue)

-- | What was paid for what is still held.
summaryPurchaseCost :: InvestmentSummary -> Maybe Decimal
summaryPurchaseCost = summaryFigure (.purchaseCost)

-- | Income that was never paid out and is part of what is still held.
summaryRetainedIncome :: InvestmentSummary -> Maybe Decimal
summaryRetainedIncome = summaryFigure (.retainedIncome)

summaryGainLoss :: InvestmentSummary -> Maybe Decimal
summaryGainLoss = summaryFigure (.unrealisedGain)

summaryAttributedIncome :: InvestmentSummary -> Maybe Decimal
summaryAttributedIncome = summaryFigure (.attributedIncome)

summaryRealisedGain :: InvestmentSummary -> Maybe Decimal
summaryRealisedGain = summaryFigure (.realisedGain)

summaryFees :: InvestmentSummary -> Maybe Decimal
summaryFees = summaryFigure (.feesPaid)

-- | Money put in less money taken out.
summaryNetContribution :: InvestmentSummary -> Maybe Decimal
summaryNetContribution = summaryFigure (.netContribution)

summaryTotalProfit :: InvestmentSummary -> Maybe Decimal
summaryTotalProfit = summaryFigure (.totalProfit)

summaryXirr :: InvestmentSummary -> Maybe Decimal
summaryXirr = summaryFigure (.annualReturn)

summaryWarnings :: InvestmentSummary -> [InvestmentWarning]
summaryWarnings = \case
    NeverInvested -> []
    Invested figures -> figures.warnings

summaryCompleteness :: InvestmentSummary -> InvestmentCompleteness
summaryCompleteness = \case
    NeverInvested -> Complete
    Invested figures
        | isNothing figures.marketValue && isNothing figures.purchaseCost -> Unavailable
        | not (any isGap figures.warnings) && all isJust amounts -> Complete
        | otherwise -> Partial
      where
        -- Every figure is known then; the notice only says how one was read.
        isGap warning =
            case warning.kind of
                UnmappedGainAccount _ -> False
                _ -> True
        amounts =
            [ figures.marketValue
            , figures.purchaseCost
            , figures.attributedIncome
            , figures.realisedGain
            , figures.feesPaid
            , figures.totalProfit
            ]

data InvestmentRow
    = ChildAccount Text
    | -- | What the scope holds or earned itself, outside every child.
      NotAttributed
    deriving stock (Eq, Show)

-- | The whole portfolio's history, from which every scope and day is read.
data InvestmentPerformanceContext = InvestmentPerformanceContext
    { valuer :: Valuer
    , dustOf :: Text -> Decimal
    , history :: PortfolioHistory
    }

-- | Prepare every summary up to the as-of day. Later entries and prices are left out.
prepareInvestmentPerformance ::
    Snapshot ->
    Day ->
    Investment.AssetClassMappings ->
    Investment.InvestmentMappings ->
    Text ->
    InvestmentPerformanceContext
prepareInvestmentPerformance snapshot asOfDay assetClasses mappings commodity =
    InvestmentPerformanceContext
        { valuer
        , dustOf = negligibleIn snapshot
        , history = portfolioHistory snapshot asOfDay assetClasses mappings valuer
        }
  where
    valuer = mkValuer (throughDay asOfDay snapshot) commodity

summaryAtPrepared :: InvestmentPerformanceContext -> Maybe Text -> Day -> InvestmentSummary
summaryAtPrepared context scope day =
    summaryOf context scope (ownedWithin scope context.history) day

-- | One scope on several days, given in order.
summariesAtPrepared ::
    InvestmentPerformanceContext -> Maybe Text -> [Day] -> [InvestmentSummary]
summariesAtPrepared context scope =
    summariesOf context scope (ownedWithin scope context.history)

{- | The accounts directly below a scope, with their summaries. They add up to the
scope's own summary, for which what no child owns gets a row of its own.
-}
summaryRowsAt ::
    InvestmentPerformanceContext -> Maybe Text -> Day -> [(InvestmentRow, InvestmentSummary)]
summaryRowsAt context scope day =
    [ (ChildAccount child, summaryAtPrepared context (Just child) day)
    | child <- children
    ]
        <> [ (NotAttributed, summaryOf context scope unattributed day)
           | any (isJust . Map.lookupLE day) unattributed
           ]
  where
    children = childrenOf scope (investmentAccountsAt context scope day)
    unattributed =
        Map.filterWithKey
            (\owner _ -> not (any (`ownsWithin` owner) children))
            (ownedWithin scope context.history)
    ownsWithin child = maybe False (child `accountWithin`)

ownedWithin :: Maybe Text -> PortfolioHistory -> PortfolioHistory
ownedWithin Nothing history = history
ownedWithin (Just scope) history =
    Map.filterWithKey (\owner _ -> maybe False (scope `accountWithin`) owner) history

summaryOf ::
    InvestmentPerformanceContext -> Maybe Text -> PortfolioHistory -> Day -> InvestmentSummary
summaryOf context scope owned day =
    case summariesOf context scope owned [day] of
        summary : _ -> summary
        [] -> NeverInvested

summariesOf ::
    InvestmentPerformanceContext -> Maybe Text -> PortfolioHistory -> [Day] -> [InvestmentSummary]
summariesOf context scope owned days =
    [ maybe NeverInvested (\owns -> Invested (figuresOn context scope owns rate)) holding
    | (day, holding) <- zip days holdings
    , let rate = Map.lookup day rates
    ]
  where
    holdings = fmap (holdingOn context owned) days
    -- From the first flow of unknown worth on there is no rate.
    (knownFlows, unknownFlows) = Map.partition (isJust . knownWorth) (dailyFlows owned)
    isRated day =
        maybe True ((day <) . fst) (Map.lookupMin unknownFlows)
            && maybe False (<= day) firstHeld
            && startsWithPayment
    -- A holding that starts with money taken out is a loan. Its rate would show a gain
    -- as a loss.
    startsWithPayment =
        maybe False ((< 0) . Xirr.cashFlowAmount) $
            List.find ((/= 0) . Xirr.cashFlowAmount) (dropWhile beforeHolding flows)
    beforeHolding flow = Just (Xirr.cashFlowDate flow) < firstHeld
    -- Income and fees with nothing invested behind them have no rate of return.
    firstHeld =
        minimumMaybe
            (mapMaybe (fmap fst . Map.lookupMin . Map.filter hasHeld) (Map.elems owned))
    hasHeld accountDay = not (Map.null accountDay.closing.held)
    rates =
        Map.fromList (zip (fmap Xirr.cashFlowDate closings) (Xirr.xirrsOn flows closings))
    flows =
        [ Xirr.cashFlow day amount
        | (day, worth) <- Map.toList knownFlows
        , Just amount <- [knownWorth worth]
        ]
    closings =
        [ Xirr.cashFlow day value
        | (day, Just holding) <- zip days holdings
        , isRated day
        , Just value <- [holding.market]
        ]

-- | What a scope owns on a day, at that day's prices.
data Holding = Holding
    { figures :: Figures
    , quantities :: [(Text, Maybe Decimal)]
    -- ^ The commodities held, and what they are worth.
    , market :: Maybe Decimal
    }

holdingOn :: InvestmentPerformanceContext -> PortfolioHistory -> Day -> Maybe Holding
holdingOn context owned day =
    case mapMaybe (Map.lookupLE day) (Map.elems owned) of
        [] -> Nothing
        latest ->
            let figures = foldMap ((.closing) . snd) latest
                quantities =
                    [ (symbol, (quantity *) <$> context.valuer.priceOn day symbol)
                    | (symbol, quantity) <- Map.toList figures.held
                    , abs quantity >= context.dustOf symbol
                    ]
             in Just Holding{figures, quantities, market = sum <$> traverse snd quantities}

dailyFlows :: PortfolioHistory -> Map Day Worth
dailyFlows = Map.unionsWith (<>) . fmap (fmap (.moneyMoved)) . Map.elems

figuresOn ::
    InvestmentPerformanceContext ->
    Maybe Text ->
    Holding ->
    Maybe (Either Xirr.XirrError Xirr.AnnualRate) ->
    InvestmentFigures
figuresOn context scope Holding{figures, quantities, market} rate =
    InvestmentFigures
        { marketValue = rounded <$> market
        , purchaseCost = known figures.cost
        , retainedIncome = known figures.retained
        , unrealisedGain = market >>= \value -> known (knownAs value `minusWorth` basis)
        , attributedIncome = known figures.income
        , realisedGain =
            known ((figures.moneyOut <> basis <> figures.fees) `minusWorth` figures.income)
        , feesPaid = known figures.fees
        , netContribution = known (mempty `minusWorth` figures.moneyOut)
        , totalProfit = market >>= \value -> known (knownAs value <> figures.moneyOut)
        , annualReturn = rate >>= either (const Nothing) (Just . Xirr.annualRate)
        , warnings = raised
        }
  where
    commodity = context.valuer.target
    basis = figures.cost <> figures.retained
    known = fmap rounded . knownWorth
    unknownCosts = unknownsIn basis
    unknownPayments =
        unknownsIn figures.moneyOut <> unknownsIn figures.income <> unknownsIn figures.fees
    raised =
        fmap
            (\kind -> InvestmentWarning{kind, account = Nothing})
            ( [MissingPrice commodity symbol | (symbol, Nothing) <- quantities]
                <> List.nub
                    ( fmap costWarning (Set.toList unknownCosts)
                        <> paymentWarnings (unknownPayments `Set.difference` unknownCosts)
                    )
            )
            <> fmap
                (\kind -> InvestmentWarning{kind, account = scope})
                ( fmap UnmappedIncomeAccount (Set.toList figures.uncountedIncome)
                    <> fmap UnmappedGainAccount (Set.toList figures.presumedGains)
                    <> [UnresolvedReturn | Just (Left problem) <- [rate], isNotable problem]
                )
    -- A price on or before the first of these days serves the later ones too.
    paymentWarnings unknowns =
        [ MissingPastPrice commodity symbol day
        | (symbol, day) <-
            Map.toList . Map.fromListWith min $
                [(symbol, day) | Unpriced symbol day <- Set.toList unknowns]
        ]
            <> [SoldMoreThanHeld symbol | SoldShort _ symbol <- Set.toList unknowns]
    costWarning = \case
        Unpriced symbol _
            | Map.member symbol figures.held -> MissingCost symbol
            | otherwise -> ForeignCost commodity symbol
        SoldShort _ symbol -> SoldMoreThanHeld symbol

-- | More places than this only record how an average was rounded.
rounded :: Decimal -> Decimal
rounded amount
    | decimalPlaces amount > 12 = normalizeDecimal (roundTo 12 amount)
    | otherwise = amount

{- | Money taken out of a scope, less money put in, on each day up to the given one.
There is none if the worth of one of them is unknown.
-}
moneyFlowsAt :: InvestmentPerformanceContext -> Maybe Text -> Day -> Maybe [Xirr.CashFlow]
moneyFlowsAt context scope day =
    fmap (uncurry Xirr.cashFlow) . Map.toList
        <$> traverse knownWorth (Map.takeWhileAntitone (<= day) flows)
  where
    flows = dailyFlows (ownedWithin scope context.history)

-- | Whether a missing rate is worth a warning, rather than simply too early to tell.
isNotable :: Xirr.XirrError -> Bool
isNotable = \case
    Xirr.InsufficientCashFlows -> False
    Xirr.CashFlowsDoNotChangeSign -> False
    Xirr.CashFlowOutsideNumericalRange -> True
    Xirr.NoConvergentRate -> True
    Xirr.AmbiguousRates -> True

-- | Every account of a scope that held or earned something by a day.
investmentAccountsAt :: InvestmentPerformanceContext -> Maybe Text -> Day -> [Text]
investmentAccountsAt context scope day =
    [ account
    | (Just account, days) <- Map.toList (ownedWithin scope context.history)
    , isJust (Map.lookupLE day days)
    ]

{- | The account list is a parameter, not rediscovered here, so a single
lookup can serve both a parent's children and every child's own child-check.
-}
childrenOf :: Maybe Text -> [Text] -> [Text]
childrenOf scope accounts =
    Set.toList . Set.fromList $
        mapMaybe childOf (filter (\name -> maybe True (`accountWithin` name) scope) accounts)
  where
    parentParts = maybe ["assets"] HledgerAccountName.accountNameComponents scope
    childOf name =
        let parts = HledgerAccountName.accountNameComponents name
         in if length parts > length parentParts
                then Just (Text.intercalate ":" (take (length parentParts + 1) parts))
                else Nothing

firstInvestmentDay :: InvestmentPerformanceContext -> Maybe Text -> Maybe Day
firstInvestmentDay context scope =
    minimumMaybe
        [ day
        | days <- Map.elems (ownedWithin scope context.history)
        , Just (day, _) <- [Map.lookupMin days]
        ]

{- | The key, first day and last day of each timeline period, up to and including
the one that contains the as-of day. That one ends on the as-of day.
-}
reportPeriods :: Cadence -> Day -> Day -> [(Text, Day, Day)]
reportPeriods cadence firstDay asOfDay =
    [ (reportPeriodKey period, reportPeriodStart period, min asOfDay (reportPeriodEnd period))
    | period <- selectedPeriods
    ]
  where
    periods = periodsBetween cadence firstDay asOfDay
    selectedPeriods =
        case cadence of
            EveryMonth -> takeLast 24 periods
            EveryFiscalYear _ -> periods

validateScope :: Maybe Text -> Either AppError (Maybe Text)
validateScope requested =
    case requested >>= scopeText of
        Nothing -> Right Nothing
        Just scope
            | "assets" `accountWithin` scope -> Right (Just scope)
            | otherwise -> Left (InvalidRequest "Account prefix must be an asset account.")

scopeText :: Text -> Maybe Text
scopeText value
    | Text.null (Text.strip value) = Nothing
    | otherwise = Just (Text.strip value)
