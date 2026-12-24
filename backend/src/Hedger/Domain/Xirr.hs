{- | Generic XIRR calculation over externally supplied cash flows.

Amounts use the investor perspective: contributions are negative and proceeds
are positive.  The returned annual rate is a fraction, so @0.1@ means 10%.
-}
module Hedger.Domain.Xirr (
    AnnualRate,
    CashFlow,
    XirrError (..),
    annualRate,
    cashFlow,
    cashFlowAmount,
    cashFlowDate,
    xirr,
    xirrsOn,
) where

import Data.Decimal (Decimal, decimalMantissa, decimalPlaces, realFracToDecimal)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Time (Day, diffDays)
import Numeric.RootFinding qualified as RootFinding

-- * Flows and rates

newtype CashFlow
    = CashFlow (Day, Decimal)
    deriving stock (Eq, Show)

newtype AnnualRate
    = AnnualRate Decimal
    deriving stock (Eq, Show)

data XirrError
    = InsufficientCashFlows
    | CashFlowsDoNotChangeSign
    | CashFlowOutsideNumericalRange
    | NoConvergentRate
    | AmbiguousRates
    deriving stock (Eq, Show)

cashFlow :: Day -> Decimal -> CashFlow
cashFlow day amount = CashFlow (day, amount)

cashFlowDate :: CashFlow -> Day
cashFlowDate (CashFlow (day, _)) = day

cashFlowAmount :: CashFlow -> Decimal
cashFlowAmount (CashFlow (_, amount)) = amount

annualRate :: AnnualRate -> Decimal
annualRate (AnnualRate rate) = rate

-- * Solving for a rate

{- | Calculate an annualised internal rate of return using Actual/365 fixed.

The root search works in @log (1 + rate)@ space.  This guarantees rates stay
strictly greater than -100% while allowing a broad, deterministic search
interval of -99.9999% through 100,000,000%.  Sign-changing roots found in that
interval are refined with Ridders' bracketed method.  More than one distinct
root is reported rather than chosen arbitrarily.
-}
xirr :: [CashFlow] -> Either XirrError AnnualRate
xirr cashFlows = do
    flows <- numericalCashFlows (normalise cashFlows)
    validateCashFlows flows
    let terms = npvTerms flows
    uniqueRate (rootCandidates terms (brackets terms))

uniqueRate :: [Double] -> Either XirrError AnnualRate
uniqueRate candidates =
    case distinctRoots candidates of
        [] -> Left NoConvergentRate
        [root] ->
            let rate = exp root - 1
             in if finite rate
                    then Right (AnnualRate (realFracToDecimal 12 rate))
                    else Left NoConvergentRate
        _ -> Left AmbiguousRates

-- * Rates on several days

{- | The rate on several days: for each closing value, given in date order, that of the
flows up to its day and the value itself.

Finding where the NPV changes sign takes over a thousand passes over the flows. Each
pass can note its running total on every closing day, so many days cost little more
than one.
-}
xirrsOn :: [CashFlow] -> [CashFlow] -> [Either XirrError AnnualRate]
xirrsOn cashFlows closings =
    case numericalCashFlows (normalise cashFlows) of
        Left _ -> fmap (xirr . withFlows) closings
        Right flows ->
            zipWith
                (\closing totals -> rateFrom closing (zip searchPoints totals))
                closings
                (scans flows)
  where
    withFlows closing = closing : filter ((<= cashFlowDate closing) . cashFlowDate) cashFlows
    rateFrom closing totals = do
        flows <- numericalCashFlows (normalise (withFlows closing))
        validateCashFlows flows
        let terms = npvTerms flows
            confirmed (left, right) =
                ((left, npv terms left), (right, npv terms right))
            found = fmap (\(left, right) -> confirmed (fst left, fst right)) (signChanges totals)
        uniqueRate $
            rootCandidates
                terms
                -- Rounding can move a sign change that lies on a search point.
                (if all isBracket found then found else brackets terms)
    isBracket (left, right) =
        snd left == 0 || snd right == 0 || oppositeSigns (snd left) (snd right)
    scans flows =
        case fmap ((,0) . cashFlowDate) (take 1 closings) <> take 1 flows of
            [] -> fmap (const []) closings
            days ->
                let firstDay = minimum (fmap fst days)
                    steps = scanSteps firstDay flows closings
                 in List.transpose [scanAt logRate steps | logRate <- searchPoints]

{- | A flow, or a closing value that is only looked at. Holds the years since the
start and since the step before.
-}
data ScanStep
    = FlowStep !Double !Double !Double
    | ClosingStep !Double !Double !Double

scanSteps :: Day -> [NumericalCashFlow] -> [CashFlow] -> [ScanStep]
scanSteps firstDay = go 0
  where
    years day = fromIntegral (diffDays day firstDay) / 365
    go _ _ [] = []
    go previous flows closings@(closing : laterClosings) =
        case flows of
            (day, amount) : laterFlows
                | day <= cashFlowDate closing ->
                    FlowStep (years day) (years day - previous) amount
                        : go (years day) laterFlows closings
            _ ->
                let day = years (cashFlowDate closing)
                    amount = decimalToDoubleOrZero (cashFlowAmount closing)
                 in ClosingStep day (day - previous) amount
                        : go previous flows laterClosings

{- | The NPV on each closing day. Like 'npv' it discounts towards whichever end keeps
the factors at most one, so nothing overflows.
-}
scanAt :: Double -> [ScanStep] -> [Double]
scanAt logRate = if logRate < 0 then compounding 0 else discounting 0
  where
    compounding :: Double -> [ScanStep] -> [Double]
    compounding !total = \case
        [] -> []
        FlowStep _ since amount : rest -> compounding (total * exp (logRate * since) + amount) rest
        ClosingStep _ since amount : rest ->
            (total * exp (logRate * since) + amount) : compounding total rest
    discounting :: Double -> [ScanStep] -> [Double]
    discounting !total = \case
        [] -> []
        FlowStep years _ amount : rest ->
            discounting (total + amount * exp (negate logRate * years)) rest
        ClosingStep years _ amount : rest ->
            (total + amount * exp (negate logRate * years)) : discounting total rest

-- * Preparing flows

type NumericalCashFlow = (Day, Double)

normalise :: [CashFlow] -> [CashFlow]
normalise cashFlows = [cashFlow day amount | (day, amount) <- Map.toAscList grouped, amount /= 0]
  where
    grouped = Map.fromListWith (+) [(cashFlowDate flow, cashFlowAmount flow) | flow <- cashFlows]

numericalCashFlows :: [CashFlow] -> Either XirrError [NumericalCashFlow]
numericalCashFlows = traverse toNumerical
  where
    toNumerical flow =
        case decimalToDouble (cashFlowAmount flow) of
            Just amount -> Right (cashFlowDate flow, amount)
            Nothing -> Left CashFlowOutsideNumericalRange

decimalToDouble :: Decimal -> Maybe Double
decimalToDouble decimal =
    let places = fromIntegral (decimalPlaces decimal) :: Int
        amount = (fromInteger (decimalMantissa decimal) :: Double) / ((10 :: Double) ^ places)
     in if finite amount
            then Just amount
            else Nothing

decimalToDoubleOrZero :: Decimal -> Double
decimalToDoubleOrZero = fromMaybe 0 . decimalToDouble

validateCashFlows :: [NumericalCashFlow] -> Either XirrError ()
validateCashFlows flows
    | length flows < 2 = Left InsufficientCashFlows
    | not (any ((< 0) . snd) flows && any ((> 0) . snd) flows) = Left CashFlowsDoNotChangeSign
    | otherwise = Right ()

-- * Root search

type Bracket = ((Double, Double), (Double, Double))

rootCandidates :: NpvTerms -> [Bracket] -> [Double]
rootCandidates terms = concatMap solve
  where
    solve (left, right) =
        case (snd left, snd right) of
            (0, _) -> [fst left]
            (_, 0) -> [fst right]
            _ ->
                case RootFinding.ridders riddersParameters (fst left, fst right) (npv terms) of
                    RootFinding.Root root
                        | finite root -> [root]
                    _ -> []

brackets :: NpvTerms -> [Bracket]
brackets terms = signChanges [(point, npv terms point) | point <- searchPoints]

signChanges :: [(Double, Double)] -> [Bracket]
signChanges values =
    [ (left, right)
    | (left, right) <- zip values (drop 1 values)
    , snd left == 0 || snd right == 0 || oppositeSigns (snd left) (snd right)
    ]

searchPoints :: [Double]
searchPoints =
    [ minimumLogRate
        + (maximumLogRate - minimumLogRate) * fromIntegral index / fromIntegral searchIntervals
    | index <- [0 .. searchIntervals]
    ]

minimumLogRate :: Double
minimumLogRate = log 0.000001

maximumLogRate :: Double
maximumLogRate = log 1000001

searchIntervals :: Int
searchIntervals = 1024

riddersParameters :: RootFinding.RiddersParam
riddersParameters =
    RootFinding.RiddersParam
        { RootFinding.riddersMaxIter = 100
        , RootFinding.riddersTol = RootFinding.AbsTol 0.000000000001
        }

-- * Net present value

{- | Cash flows reduced to the only two numbers 'npv' needs per flow: the year
fraction since the first flow, and the amount scaled by the largest flow.
'brackets' evaluates the same flows at every one of 'searchPoints', so the date
arithmetic and scaling are done once here instead of once per rate.
-}
data NpvTerms = NpvTerms
    { terms :: [(Double, Double)]
    , lastFraction :: Double
    }

npvTerms :: [NumericalCashFlow] -> NpvTerms
npvTerms [] = NpvTerms{terms = [], lastFraction = 0}
npvTerms flows@((firstDay, _) : _) =
    NpvTerms
        { terms = [(yearFraction day, amount / scale) | (day, amount) <- flows]
        , lastFraction = yearFraction lastDay
        }
  where
    lastDay = fst (List.foldl' (\_ latest -> latest) (firstDay, 0) flows)
    yearFraction day = fromIntegral (diffDays day firstDay) / 365
    scale = maximum (fmap (abs . snd) flows)

{- | A scaled NPV.  Scaling by the largest cash flow and by a date-dependent
positive factor keeps evaluation finite without changing the locations of
zeros.
-}
npv :: NpvTerms -> Double -> Double
npv prepared logRate =
    sum
        [ amount * exp (negate logRate * (fraction - reference))
        | (fraction, amount) <- prepared.terms
        ]
  where
    reference
        | logRate < 0 = prepared.lastFraction
        | otherwise = 0

-- * Numeric helpers

distinctRoots :: [Double] -> [Double]
distinctRoots = List.foldl' appendDistinct [] . List.sort
  where
    appendDistinct [] value = [value]
    appendDistinct accepted value
        | closeTo value (last accepted) = accepted
        | otherwise = accepted <> [value]
    closeTo left right = abs (left - right) <= 0.00000001

oppositeSigns :: Double -> Double -> Bool
oppositeSigns left right = (left < 0 && right > 0) || (left > 0 && right < 0)

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)
