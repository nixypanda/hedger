module Hedger.Config.HostSpec (
    hostSpec,
) where

import Data.Aeson (FromJSON, eitherDecodeStrict')
import Data.ByteString qualified as ByteString
import Data.Either (isLeft, isRight)
import Data.Text (Text)
import GHC.Generics (Generic)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Hedger.Config.Host (
    HostPattern (..),
    matchesAllowedHost,
    parseAllowedHost,
    parseHostHeader,
    parseListenAddress,
 )

hostSpec :: TestTree
hostSpec =
    testGroup
        "host parsing"
        [ testCase "parity fixture allowed hosts" parityAllowedHosts
        , testCase "parity fixture listen addresses" parityListenAddresses
        , testCase "parses and normalizes Host headers" parsesHostHeaders
        , testCase "matches allowed host patterns and ports" matchesPatterns
        , testCase "normalizes IPv6 and listen address case" normalizesHosts
        , testCase "rejects numeric-only listen addresses" rejectsNumericListenAddresses
        ]

data HostParityFixture = HostParityFixture
    { validAllowedHosts :: [Text]
    , invalidAllowedHosts :: [Text]
    , validListenAddresses :: [Text]
    , invalidListenAddresses :: [Text]
    }
    deriving stock (Generic)
    deriving anyclass (FromJSON)

loadFixture :: IO HostParityFixture
loadFixture = do
    raw <- ByteString.readFile "test/fixtures/host-parity.json"
    case eitherDecodeStrict' raw of
        Left problem -> assertFailure problem >> fail problem
        Right fixture -> pure fixture

parityAllowedHosts :: IO ()
parityAllowedHosts = do
    HostParityFixture{..} <- loadFixture
    mapM_ (assertParses "valid allowed host" isRight parseAllowedHost) validAllowedHosts
    mapM_ (assertParses "invalid allowed host" isLeft parseAllowedHost) invalidAllowedHosts

parityListenAddresses :: IO ()
parityListenAddresses = do
    HostParityFixture{..} <- loadFixture
    mapM_
        (assertParses "valid listen address" isRight parseListenAddress)
        validListenAddresses
    mapM_
        (assertParses "invalid listen address" isLeft parseListenAddress)
        invalidListenAddresses

assertParses ::
    String ->
    (Either Text value -> Bool) ->
    (Text -> Either Text value) ->
    Text ->
    IO ()
assertParses label expected parse value =
    assertBool (label <> " " <> show value) (expected (parse value))

parsesHostHeaders :: IO ()
parsesHostHeaders = do
    assertEqual
        "host with port"
        (Right (HostPattern "hedger.test" (Just 8080)))
        (parseHostHeader "hedger.test:8080")
    assertEqual
        "mixed-case host is lowercased"
        (Right (HostPattern "hedger.test" Nothing))
        (parseHostHeader "HEDGER.Test")
    assertEqual
        "outer whitespace is trimmed"
        (Right (HostPattern "hedger.test" (Just 443)))
        (parseHostHeader "  hedger.test:443  ")
    assertBool "invalid UTF-8 rejected" (isLeft (parseHostHeader (ByteString.pack [0xff])))
    assertBool "empty header rejected" (isLeft (parseHostHeader ""))
    assertBool "space inside header rejected" (isLeft (parseHostHeader "bad host"))

matchesPatterns :: IO ()
matchesPatterns = do
    let matches allowed request = do
            allowedPattern <- requireAllowed allowed
            requestPattern <- requireAllowed request
            pure (matchesAllowedHost allowedPattern requestPattern)
    matches "hedger.test" "hedger.test:8080" >>= assertEqual "portless allows any port" True
    matches "hedger.test" "hedger.test" >>= assertEqual "portless allows no port" True
    matches "hedger.test:8443" "hedger.test:8443" >>= assertEqual "exact port matches" True
    matches "hedger.test:8443" "hedger.test:8080" >>= assertEqual "port mismatch rejected" False
    matches "hedger.test:8443" "hedger.test" >>= assertEqual "missing port rejected" False
    matches "HEDGER.TEST" "hedger.test:80" >>= assertEqual "case-insensitive match" True
    matches "[2001:DB8::A]" "[2001:db8::a]:443" >>= assertEqual "IPv6 case-insensitive" True

normalizesHosts :: IO ()
normalizesHosts = do
    assertEqual
        "bracketed IPv6 normalized"
        (Right (HostPattern "[2001:db8::a]" (Just 443)))
        (parseAllowedHost "[2001:DB8::A]:443")
    assertEqual "bare IPv6 listen address" (Right "::1") (parseListenAddress "::1")
    assertEqual "wildcard listen address" (Right "*") (parseListenAddress "*")
    assertEqual
        "hostname listen address normalized"
        (Right "localhost")
        (parseListenAddress "LOCALHOST")

rejectsNumericListenAddresses :: IO ()
rejectsNumericListenAddresses =
    mapM_
        (assertParses "reject numeric listen" isLeft parseListenAddress)
        ["123", "01", "256", "1.2.3", "1.2.3.4.5", "01.2.3.4"]

requireAllowed :: Text -> IO HostPattern
requireAllowed value =
    case parseAllowedHost value of
        Left problem -> assertFailure (show problem) >> fail "invalid fixture"
        Right patternValue -> pure patternValue
