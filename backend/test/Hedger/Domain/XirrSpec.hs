module Hedger.Domain.XirrSpec (
    xirrSpec,
) where

import Data.Decimal (Decimal, realFracToDecimal)
import Data.Time (Day (ModifiedJulianDay), addDays)
import Hedgehog (Gen, Property, PropertyT, assert, failure, footnote, forAll, property)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, testCase)
import Test.Tasty.Hedgehog (testProperty)

import Hedger.Domain.Xirr (
    AnnualRate,
    CashFlow,
    XirrError,
    annualRate,
    cashFlow,
    cashFlowAmount,
    cashFlowDate,
    xirr,
    xirrsOn,
 )

xirrSpec :: TestTree
xirrSpec =
    testGroup
        "XIRR"
        [ testProperty "positive scaling preserves XIRR" positiveScalingPreservesXirr
        , testProperty "uniformly shifting dates preserves XIRR" shiftingDatesPreservesXirr
        , testCase "rates on several days are those of each day alone" ratesOnSeveralDays
        ]

positiveScalingPreservesXirr :: Property
positiveScalingPreservesXirr =
    property $ do
        flows <- forAll genCashFlows
        scale <- forAll (Gen.integral (Range.linear 1 100) :: Gen Integer)
        assertSameRate (xirr flows) (xirr (scaleCashFlows scale flows))

shiftingDatesPreservesXirr :: Property
shiftingDatesPreservesXirr =
    property $ do
        flows <- forAll genCashFlows
        offset <- forAll (Gen.integral (Range.linear 1 10000) :: Gen Integer)
        assertSameRate (xirr flows) (xirr (shiftCashFlows offset flows))

assertSameRate :: Either XirrError AnnualRate -> Either XirrError AnnualRate -> PropertyT IO ()
assertSameRate left right =
    case (left, right) of
        (Right first, Right second) ->
            assert
                ( abs
                    ( decimalDouble (annualRate first)
                        - decimalDouble (annualRate second)
                    )
                    < 0.0000001
                )
        _ -> do
            footnote ("first result: " <> show left)
            footnote ("second result: " <> show right)
            failure

genCashFlows :: Gen [CashFlow]
genCashFlows = do
    start <- ModifiedJulianDay <$> Gen.integral (Range.linear 40000 70000)
    principal <- Gen.integral (Range.linear 100 10000)
    contribution <- Gen.integral (Range.linear 0 5000)
    contributionDay <- Gen.integral (Range.linear 1 364)
    terminalDay <- Gen.integral (Range.linear 365 3650)
    multiplier <- Gen.double (Range.linearFrac 0.6 2.0)
    let terminal =
            realFracToDecimal 6 (fromIntegral (principal + contribution) * multiplier :: Double)
        intermediate =
            [ cashFlow (addDays contributionDay start) (negate (fromInteger contribution))
            | contribution > 0
            ]
    pure
        ( cashFlow start (negate (fromInteger principal))
            : intermediate <> [cashFlow (addDays terminalDay start) terminal]
        )

scaleCashFlows :: Integer -> [CashFlow] -> [CashFlow]
scaleCashFlows scale =
    fmap (\flow -> cashFlow (cashFlowDate flow) (fromInteger scale * cashFlowAmount flow))

shiftCashFlows :: Integer -> [CashFlow] -> [CashFlow]
shiftCashFlows offset =
    fmap (\flow -> cashFlow (addDays offset (cashFlowDate flow)) (cashFlowAmount flow))

decimalDouble :: Decimal -> Double
decimalDouble = realToFrac

ratesOnSeveralDays :: Assertion
ratesOnSeveralDays =
    assertEqual "rates" (fmap alone closings) (xirrsOn flows closings)
  where
    day = ModifiedJulianDay
    flows = [cashFlow (day 0) (-1000), cashFlow (day 400) (-500), cashFlow (day 900) 2000]
    -- No flow yet, a loss, a gain, and an ambiguous rate.
    closings =
        [ cashFlow (day (-10)) 0
        , cashFlow (day 100) 900
        , cashFlow (day 500) 1700
        , cashFlow (day 5000) (-1)
        ]
    alone closing =
        xirr (closing : filter ((<= cashFlowDate closing) . cashFlowDate) flows)
