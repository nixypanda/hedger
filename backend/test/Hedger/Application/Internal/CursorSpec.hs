module Hedger.Application.Internal.CursorSpec (
    cursorSpec,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day (ModifiedJulianDay))
import Hedgehog (Gen, Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, testCase)
import Test.Tasty.Hedgehog (testProperty)

import Hedger.Application.Internal.Cursor (
    decodeRegisterCursor,
    decodeTransactionCursor,
    encodeRegisterCursor,
    encodeTransactionCursor,
 )
import Hedger.Application.PageRequest (DateRange, allDates, mkDateRange)
import Hedger.Domain.Error (AppError (..))

cursorSpec :: TestTree
cursorSpec =
    testGroup
        "cursor encode/decode"
        [ testGroup
            "transaction cursor"
            [ testProperty "roundtrip: decode . encode = Right offset" roundtrip
            , testProperty "rejects tampered checksum" rejectsTamperedChecksum
            , testProperty "rejects malformed cursors" rejectsMalformedCursors
            ]
        , testGroup
            "register cursor"
            [ testProperty "roundtrip: decode . encode = Right offset" registerRoundtrip
            , testProperty "rejects tampered checksum" registerRejectsTamperedChecksum
            , testProperty "rejects malformed cursors" registerRejectsMalformedCursors
            , testCase "rejects a cursor from when the oldest entries came first" rejectsOldestFirst
            ]
        ]

-- * Transaction cursor
roundtrip :: Property
roundtrip =
    property $ do
        offset <- forAll genCursorPosition
        revision <- forAll genText
        query <- forAll genText
        referenceDate <- forAll genReferenceDate
        let cursor = encodeTransactionCursor revision query referenceDate offset
        decodeTransactionCursor revision query referenceDate cursor === Right offset

rejectsTamperedChecksum :: Property
rejectsTamperedChecksum =
    property $ do
        offset <- forAll genCursorPosition
        revision <- forAll genText
        query <- forAll genText
        referenceDate <- forAll genReferenceDate
        let cursor = encodeTransactionCursor revision query referenceDate offset
            tampered = cursor <> "x"
        -- Append extra text so the checksum is always wrong
        case decodeTransactionCursor revision query referenceDate tampered of
            Left (InvalidCursor _) -> return ()
            other -> fail $ "expected InvalidCursor, got: " <> show other

rejectsMalformedCursors :: Property
rejectsMalformedCursors =
    property $ do
        revision <- forAll genText
        query <- forAll genText
        referenceDate <- forAll genReferenceDate
        malformed <- forAll genMalformedCursor
        case decodeTransactionCursor revision query referenceDate malformed of
            Left (InvalidCursor _) -> return ()
            other -> fail $ "expected InvalidCursor, got: " <> show other

-- * Register cursor
registerRoundtrip :: Property
registerRoundtrip =
    property $ do
        offset <- forAll genCursorPosition
        revision <- forAll genText
        account <- forAll genText
        commodity <- forAll genText
        dateRange <- forAll genDateRange
        let cursor = encodeRegisterCursor revision account commodity dateRange offset
        decodeRegisterCursor revision account commodity dateRange cursor === Right offset

registerRejectsTamperedChecksum :: Property
registerRejectsTamperedChecksum =
    property $ do
        offset <- forAll genCursorPosition
        revision <- forAll genText
        account <- forAll genText
        commodity <- forAll genText
        dateRange <- forAll genDateRange
        let cursor = encodeRegisterCursor revision account commodity dateRange offset
            tampered = cursor <> "x"
        case decodeRegisterCursor revision account commodity dateRange tampered of
            Left (InvalidCursor _) -> return ()
            other -> fail $ "expected InvalidCursor, got: " <> show other

registerRejectsMalformedCursors :: Property
registerRejectsMalformedCursors =
    property $ do
        revision <- forAll genText
        account <- forAll genText
        commodity <- forAll genText
        dateRange <- forAll genDateRange
        malformed <- forAll genMalformedRegisterCursor
        case decodeRegisterCursor revision account commodity dateRange malformed of
            Left (InvalidCursor _) -> return ()
            other -> fail $ "expected InvalidCursor, got: " <> show other

rejectsOldestFirst :: Assertion
rejectsOldestFirst =
    assertEqual
        "decoded"
        (Left (InvalidCursor "The cursor ordering is not supported."))
        (decodeRegisterCursor "revision" "assets" "INR" allDates oldestFirst)
  where
    oldestFirst =
        Text.intercalate
            "."
            [ "register-v2"
            , "50"
            , "b5f927bae9a11c2967a368e3e9bd9e75"
            , "32bb636196f91ed59d7a49190e26b42c"
            , "4ffae8c8c3bda724e6cc853513870137"
            , "d41d8cd98f00b204e9800998ecf8427e"
            , "d41d8cd98f00b204e9800998ecf8427e"
            , "e258bcbf482c7a733c19b84046b8922a"
            , "480dd940156cb01ed0f3d3228e46486e"
            ]

-- * Generators
genCursorPosition :: Gen Int
genCursorPosition = Gen.int (Range.linear 0 10000)

genText :: Gen Text
genText = Text.pack <$> Gen.list (Range.linear 1 50) Gen.alphaNum

genReferenceDate :: Gen Day
genReferenceDate = ModifiedJulianDay <$> Gen.integral (Range.linear 40000 80000)

genOptionalDay :: Gen (Maybe Day)
genOptionalDay =
    Gen.choice [pure Nothing, Just . ModifiedJulianDay <$> Gen.integral (Range.linear 40000 80000)]

genDateRange :: Gen DateRange
genDateRange = do
    start <- genOptionalDay
    end <- genOptionalDay
    case mkDateRange start end of
        Right dateRange -> pure dateRange
        Left _ ->
            case mkDateRange end start of
                Right dateRange -> pure dateRange
                Left _ -> fail "Expected ordered dates after swapping bounds"

genMalformedCursor :: Gen Text
genMalformedCursor =
    Gen.choice
        [ pure ""
        , pure "not-a-cursor"
        , pure "v2.1.2024-01-01.abc.def.ghi.jkl"
        , pure "v1.abc.def.ghi.jkl.mno.pqr"
        , pure "v1.1.2024-01-01"
        , pure "v1.1.2024-01-01.abc.def.ghi.jkl.extra"
        ]

genMalformedRegisterCursor :: Gen Text
genMalformedRegisterCursor =
    Gen.choice
        [ pure ""
        , pure "not-a-cursor"
        , pure "register-v2.1.abc.def.ghi.jkl.mno.pqr.stu"
        , pure "register-v1.abc.def.ghi.jkl.mno.pqr.stu"
        , pure "register-v1.1.abc.def.ghi.jkl"
        , pure "register-v1.1.abc.def.ghi.jkl.mno.pqr.stu.extra"
        ]
