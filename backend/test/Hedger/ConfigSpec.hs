module Hedger.ConfigSpec (
    configSpec,
) where

import Control.Exception (IOException, finally, try)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as ByteString
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (Gen, Property, annotateShow, assert, forAll, property)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import System.Directory (
    createDirectory,
    createFileLink,
    emptyPermissions,
    getTemporaryDirectory,
    removeDirectoryRecursive,
    removeFile,
    setOwnerReadable,
    setOwnerWritable,
    setPermissions,
 )
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.Hedgehog (testProperty)

import Hedger.Config (
    Catalog (..),
    Config (..),
    FrontendConfig (..),
    LedgerConfig (..),
    LedgerId,
    decodeCatalogFileConfig,
    ledgerIdText,
    loadCatalogFile,
    loadCatalogFileWithFrontendRoot,
    mkConfig,
    mkLedgerId,
    parseAndLoadCatalog,
    parseCatalogOptions,
    parseConfig,
    portValue,
 )
import Hedger.Domain.Investment (AssetClass (..), InvestmentMapping (..), PerformanceAccount (..))
import Hedger.Domain.Investment qualified as Investment
import Hedger.Domain.Period (monthOfYearValue)

configSpec :: TestTree
configSpec =
    testGroup
        "configuration"
        [ testCase "requires a journal runtime path" requiresJournalPath
        , testCase "loads a named ledger catalog" loadsCatalog
        , testCase "applies referenced ledger settings" appliesReferencedSettings
        , testCase
            "resolves relative paths from another working directory"
            resolvesRelativePathsAcrossCwd
        , testCase "rejects a missing ledger settings file" rejectsMissingSettingsFile
        , testCase "rejects malformed ledger settings" rejectsMalformedSettings
        , testCase "rejects the wrong ledger settings version" rejectsWrongSettingsVersion
        , testCase "rejects deployment keys in ledger settings" rejectsDeploymentKeysInSettings
        , testCase "rejects a blank configuration path" rejectsBlankConfigPath
        , testCase "rejects a whitespace-only journal path" rejectsWhitespaceJournalPath
        , testCase "rejects mixed ledger keys" rejectsMixedLedgerKeys
        , testCase "allows a catalog without a default ledger" allowsNoDefaultLedger
        , testCase "rejects duplicate catalog IDs" rejectsDuplicateCatalogIds
        , testCase "rejects mixed configuration layouts" rejectsMixedCatalogLayout
        , testCase
            "the resolved-config builder validates the journal path"
            builderValidatesJournalPath
        , testCase "loads supported settings from YAML" loadsYaml
        , testCase "lets CLI scalar settings override YAML" cliOverridesYaml
        , testCase "loads gain mappings only from YAML" loadsGainMappings
        , testCase "loads supported asset class mappings from YAML" loadsAssetClassMappings
        , testCase "defaults asset class mappings when they are omitted" defaultsAssetClassMappings
        , testCase "rejects unsupported configuration versions" rejectsUnsupportedVersion
        , testCase "rejects malformed YAML sections" rejectsMalformedSections
        , testCase "allows empty gain-account lists" allowsEmptyGainAccounts
        , testCase "tells realised gains and fees from income" loadsPerformanceRoles
        , testCase "rejects an unknown key in a gain mapping" rejectsUnknownMappingKey
        , testCase "rejects unsupported asset class kinds" rejectsUnsupportedAssetClassKind
        , testCase "rejects asset class mappings without prefixes" rejectsEmptyAssetClassPrefixes
        , testCase "rejects duplicate asset class prefixes" rejectsDuplicateAssetClassPrefix
        , testCase "rejects overlapping asset class prefixes" rejectsOverlappingAssetClassPrefix
        , testCase
            "rejects asset class targets that do not total 100"
            rejectsInvalidAssetClassTargetTotal
        , testProperty
            "names any unknown settings key, wherever it appears"
            rejectsUnknownSettingsKey
        , testProperty
            "names any unknown key in a catalog ledger's settings"
            rejectsUnknownLedgerSettingsKey
        , testProperty "names any unknown catalog key, wherever it appears" rejectsUnknownCatalogKey
        , testCase "rejects out-of-range port and fiscal month" rejectsOutOfRangePortAndFiscalMonth
        , testCase "loads frontend configuration with defaults" loadsFrontendDefaults
        , testCase "loads explicit frontend configuration" loadsFrontendSettings
        , testCase "omits frontend configuration in API-only mode" omitsFrontend
        , testCase "applies the frontend CLI root override" appliesFrontendOverride
        , testCase "parses the frontend root CLI option" parsesFrontendOption
        , testCase "rejects frontend settings in ledger settings" rejectsFrontendInLedgerSettings
        , testCase
            "rejects frontend settings in catalog ledger entries"
            rejectsFrontendInCatalogLedger
        , testCase
            "rejects frontend settings in version-1 settings"
            rejectsFrontendInVersionOneSettings
        , testCase "rejects relative or blank frontend roots" rejectsInvalidFrontendRoots
        , testCase "rejects control characters in frontend roots" rejectsControlCharsInRoot
        , testCase "loads block-style allowed hosts" loadsBlockStyleAllowedHosts
        , testCase "rejects a table of malformed allowed hosts" rejectsMalformedAllowedHosts
        , testCase "rejects invalid allowed host entries" rejectsInvalidAllowedHosts
        , testCase "loads catalog CLI glue with frontend override" loadsCatalogCliGlue
        , testCase
            "rejects leading zeros and invalid IPv6 allowed hosts"
            rejectsLeadingZerosAndInvalidIpv6
        , testCase
            "rejects bracketed and unsupported listen addresses"
            rejectsInvalidListenAddresses
        , testCase "accepts bare IPv6 and wildcard listen addresses" acceptsBareListenAddresses
        , testCase
            "rejects a missing cleanup worker when serviceWorker is false"
            rejectsMissingCleanupWorker
        , testCase "rejects an escaping cleanup worker symlink" rejectsEscapingCleanupWorker
        , testCase "rejects unknown frontend settings" rejectsUnknownFrontendKey
        ]

requiresJournalPath :: IO ()
requiresJournalPath =
    assertEqual "" (Left "A non-empty journal path is required.") (parseConfig Nothing [])

loadsCatalog :: IO ()
loadsCatalog = withTempConfigDir $ \directory -> do
    ByteString.writeFile (directory </> "personal.settings.yaml") personalSettings
    ByteString.writeFile (directory </> "business.settings.yaml") businessSettings
    ByteString.writeFile (directory </> "catalog.yaml") catalogDocument
    catalog <-
        either (assertFailure . Text.unpack) pure
            =<< loadCatalogFile (directory </> "catalog.yaml")
    assertEqual "two ledgers" 2 (Map.size catalog.ledgers)
    assertEqual
        "configuration order"
        ["personal", "business"]
        (ledgerIdText <$> catalog.ledgerOrder)
    let Just personal = Map.lookup (requireLedgerId "personal") catalog.ledgers
    assertEqual "personal commodity" "USD" personal.ledgerConfig.defaultDisplayCommodity
    assertEqual
        "personal fiscal month"
        1
        (monthOfYearValue personal.ledgerConfig.fiscalYearStartMonth)
    let Just business = Map.lookup (requireLedgerId "business") catalog.ledgers
    assertEqual "business commodity" "EUR" business.ledgerConfig.defaultDisplayCommodity
    assertEqual
        "business fiscal month"
        7
        (monthOfYearValue business.ledgerConfig.fiscalYearStartMonth)

allowsNoDefaultLedger :: IO ()
allowsNoDefaultLedger = withTempConfigDir $ \directory -> do
    ByteString.writeFile (directory </> "personal.settings.yaml") personalSettings
    ByteString.writeFile (directory </> "catalog.yaml") noDefaultCatalogDocument
    catalog <-
        either (assertFailure . Text.unpack) pure
            =<< loadCatalogFile (directory </> "catalog.yaml")
    assertEqual "no default" Nothing catalog.defaultLedger

noDefaultCatalogDocument :: ByteString
noDefaultCatalogDocument =
    ByteString.unlines
        [ "version: 3"
        , "ledgers:"
        , "  - id: personal"
        , "    label: Personal"
        , "    journalPath: personal.journal"
        , "    configPath: personal.settings.yaml"
        ]

rejectsDuplicateCatalogIds :: IO ()
rejectsDuplicateCatalogIds = withTempConfigDir $ \directory -> do
    ByteString.writeFile (directory </> "personal.settings.yaml") personalSettings
    ByteString.writeFile (directory </> "business.settings.yaml") businessSettings
    ByteString.writeFile (directory </> "other.settings.yaml") personalSettings
    ByteString.writeFile (directory </> "catalog.yaml") (catalogDocument <> duplicateLedger)
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem ->
            assertBool
                "mentions duplicate ledger IDs"
                ("Ledger IDs must be unique." `Text.isInfixOf` problem)
        Right _ -> assertFailure "expected failure"

rejectsMixedCatalogLayout :: IO ()
rejectsMixedCatalogLayout =
    assertBool
        "top-level journal is invalid in a catalog"
        (isLeft (decodeCatalogFileConfig (catalogDocument <> "journal:\n  path: other.journal\n")))

duplicateLedger :: ByteString
duplicateLedger =
    ByteString.unlines
        [ "  - id: personal"
        , "    label: Again"
        , "    journalPath: other.journal"
        , "    configPath: other.settings.yaml"
        ]

catalogDocument :: ByteString
catalogDocument =
    ByteString.unlines
        [ "version: 3"
        , "defaultLedger: personal"
        , "ledgers:"
        , "  - id: personal"
        , "    label: Personal"
        , "    journalPath: personal.journal"
        , "    configPath: personal.settings.yaml"
        , "  - id: business"
        , "    label: Business"
        , "    journalPath: business.journal"
        , "    configPath: business.settings.yaml"
        ]

builderValidatesJournalPath :: IO ()
builderValidatesJournalPath = do
    config <- requireConfig (parseConfig Nothing ["--journal", "fixture.journal"])
    assertEqual
        ""
        (Left "A non-empty journal path is required.")
        ( mkConfig
            "  "
            config.listenAddress
            config.listenPort
            config.defaultDisplayCommodity
            config.fiscalYearStartMonth
            config.investmentMappings
            config.assetClassMappings
        )

loadsYaml :: IO ()
loadsYaml = do
    config <- requireConfig (parseConfig (Just exampleConfig) [])
    assertEqual "journal" "/var/lib/hedger/main.journal" config.journalPath
    assertEqual "listen address" "0.0.0.0" config.listenAddress
    assertEqual "port" 9000 (portValue config.listenPort)
    assertEqual "commodity" "USD" config.defaultDisplayCommodity
    assertEqual "fiscal month" 1 (monthOfYearValue config.fiscalYearStartMonth)

cliOverridesYaml :: IO ()
cliOverridesYaml = do
    config <- requireConfig (parseConfig (Just exampleConfig) overrides)
    assertEqual "journal" "/runtime/override.journal" config.journalPath
    assertEqual "listen address" "127.0.0.1" config.listenAddress
    assertEqual "port" 8081 (portValue config.listenPort)
    assertEqual "commodity" "INR" config.defaultDisplayCommodity
    assertEqual "fiscal month" 4 (monthOfYearValue config.fiscalYearStartMonth)
  where
    overrides =
        [ "--journal"
        , "/runtime/override.journal"
        , "--listen-address"
        , "127.0.0.1"
        , "--port"
        , "8081"
        , "--display-commodity"
        , "INR"
        , "--fiscal-year-start"
        , "4"
        ]

loadsGainMappings :: IO ()
loadsGainMappings = do
    config <- requireConfig (parseConfig (Just exampleConfig) [])
    mapping <-
        case Investment.mappingForAccount "assets:equity:india" config.investmentMappings of
            Nothing ->
                assertFailure "expected an inherited equity gain mapping"
                    >> fail "missing mapping"
            Just value -> pure value
    assertEqual
        "gain accounts"
        ["income:dividend:india", "income:dividend:us"]
        (Investment.accountNameText . (.account) <$> mapping.performanceAccounts)

loadsPerformanceRoles :: IO ()
loadsPerformanceRoles = do
    config <-
        requireConfig
            ( parseConfig
                ( Just . gainMappingConfig $
                    [ "realisedGainAccounts: [\"income:gains\"]"
                    , "feeAccounts: [\"expenses:brokerage\"]"
                    ]
                )
                ["--journal", "fixture.journal"]
            )
    assertEqual
        "roles"
        ( Just
            [ ("income:dividend", Investment.OtherIncome)
            , ("income:gains", Investment.RealisedGain)
            , ("expenses:brokerage", Investment.Fee)
            ]
        )
        ( fmap (\performance -> (Investment.accountNameText performance.account, performance.role))
            . (.performanceAccounts)
            <$> Investment.mappingForAccount "assets:equity" config.investmentMappings
        )

rejectsUnknownMappingKey :: IO ()
rejectsUnknownMappingKey =
    assertBool "a misspelt key" . isLeft $
        parseConfig
            (Just (gainMappingConfig ["realizedGainAccounts: [\"income:gains\"]"]))
            ["--journal", "fixture.journal"]

gainMappingConfig :: [ByteString] -> ByteString
gainMappingConfig settings =
    ByteString.unlines $
        [ "version: 1"
        , "investments:"
        , "  gainMappings:"
        , "    - assetAccount: \"assets:equity\""
        , "      gainAccounts: [\"income:dividend\"]"
        ]
            <> fmap ("      " <>) settings

loadsAssetClassMappings :: IO ()
loadsAssetClassMappings = do
    config <- requireConfig (parseConfig (Just assetClassConfig) [])
    assertAssetClass config "assets:equity:india" Equity
    assertAssetClass config "assets:debt:fund" Debt
    assertAssetClass config "assets:cash:brokerage" Cash
    assertAssetClass config "assets:gold:etf" Gold
    assertAssetClass config "assets:hybrid:fund" Hybrid
    assertAssetClass config "assets:property:home" Property
    assertAssetClass config "assets:other:holding" Other
    assertEqual
        "asset class targets"
        [Just 45, Just 25, Just 10, Just 5, Just 5, Just 5, Just 5]
        ( fmap Investment.percentageValue . (.targetPercentage)
            <$> Investment.assetClassMappingsList config.assetClassMappings
        )

defaultsAssetClassMappings :: IO ()
defaultsAssetClassMappings = do
    withoutInvestments <- requireConfig (parseConfig (Just configWithoutInvestments) [])
    withInvestments <- requireConfig (parseConfig (Just exampleConfig) [])
    assertAssetClass withoutInvestments "assets:equity:india" Other
    assertAssetClass withInvestments "assets:equity:india" Other

assertAssetClass :: Config -> Text -> AssetClass -> IO ()
assertAssetClass config account expected =
    assertEqual
        "asset class"
        expected
        (Investment.assetClassForAccount account config.assetClassMappings)

rejectsUnsupportedVersion :: IO ()
rejectsUnsupportedVersion =
    assertEqual
        ""
        (Left "Configuration version must be 1.")
        (parseConfig (Just "version: 2\n") ["--journal", "fixture.journal"])

rejectsMalformedSections :: IO ()
rejectsMalformedSections =
    assertBool
        "malformed sections must fail decoding"
        (isLeft (parseConfig (Just malformedSectionConfig) ["--journal", "fixture.journal"]))

allowsEmptyGainAccounts :: IO ()
allowsEmptyGainAccounts = do
    config <-
        requireConfig (parseConfig (Just emptyGainAccountsConfig) ["--journal", "fixture.journal"])
    mapping <-
        case Investment.mappingForAccount "assets:equity:excluded" config.investmentMappings of
            Nothing ->
                assertFailure "expected an empty child gain mapping"
                    >> fail "missing mapping"
            Just value -> pure value
    assertEqual "gain accounts" [] mapping.performanceAccounts

rejectsUnsupportedAssetClassKind :: IO ()
rejectsUnsupportedAssetClassKind =
    assertBool
        "unsupported asset class kinds must fail"
        (isLeft (parseConfig (Just invalidAssetClassKindConfig) []))

rejectsEmptyAssetClassPrefixes :: IO ()
rejectsEmptyAssetClassPrefixes =
    assertBool
        "empty asset class prefixes must fail"
        (isLeft (parseConfig (Just emptyAssetClassPrefixesConfig) []))

rejectsDuplicateAssetClassPrefix :: IO ()
rejectsDuplicateAssetClassPrefix =
    assertBool
        "duplicate asset class prefixes must fail"
        (isLeft (parseConfig (Just duplicateAssetClassPrefixConfig) []))

rejectsOverlappingAssetClassPrefix :: IO ()
rejectsOverlappingAssetClassPrefix =
    assertBool
        "overlapping asset class prefixes must fail"
        (isLeft (parseConfig (Just overlappingAssetClassPrefixConfig) []))

rejectsInvalidAssetClassTargetTotal :: IO ()
rejectsInvalidAssetClassTargetTotal =
    assertBool
        "asset class targets must total 100"
        (isLeft (parseConfig (Just invalidAssetClassTargetTotalConfig) []))

rejectsOutOfRangePortAndFiscalMonth :: IO ()
rejectsOutOfRangePortAndFiscalMonth = do
    assertBool
        "out-of-range port must fail"
        (isLeft (parseConfig Nothing ["--journal", "fixture.journal", "--port", "0"]))
    assertBool
        "out-of-range fiscal month must fail"
        (isLeft (parseConfig Nothing ["--journal", "fixture.journal", "--fiscal-year-start", "13"]))

rejectsUnknownSettingsKey :: Property
rejectsUnknownSettingsKey =
    property $ do
        (key, document) <- forAll (genWithUnknownKey completeSettings)
        annotateShow (either id (const "accepted") (parseConfig (Just document) []))
        assert (rejectsNaming key (parseConfig (Just document) []))

rejectsUnknownCatalogKey :: Property
rejectsUnknownCatalogKey =
    property $ do
        (key, document) <- forAll (genWithUnknownKey completeCatalog)
        annotateShow (either id (const "accepted") (void (decodeCatalogFileConfig document)))
        assert (rejectsNaming key (decodeCatalogFileConfig document))

rejectsUnknownLedgerSettingsKey :: Property
rejectsUnknownLedgerSettingsKey =
    property $ do
        (key, document) <- forAll (genWithUnknownKey personalSettings)
        result <- liftIO . withTempConfigDir $ \directory -> do
            ByteString.writeFile (directory </> "personal.settings.yaml") document
            ByteString.writeFile (directory </> "catalog.yaml") noDefaultCatalogDocument
            void <$> loadCatalogFile (directory </> "catalog.yaml")
        annotateShow result
        assert (rejectsNaming key result)

rejectsNaming :: Text -> Either Text value -> Bool
rejectsNaming key = either (key `Text.isInfixOf`) (const False)

{- | Inserts a key that no section defines directly before an existing key, at
that key's indentation, so every mapping in the document is reachable.
-}
genWithUnknownKey :: ByteString -> Gen (Text, ByteString)
genWithUnknownKey document = do
    key <- ("unknown" <>) <$> Gen.text (Range.linear 1 8) Gen.lower
    let numbered = zip [0 :: Int ..] (ByteString.lines document)
        keyed = [index | (index, line) <- numbered, isPlainKey line]
    position <- Gen.element keyed
    let insertBefore (index, line)
            | index == position =
                [ByteString.takeWhile (== ' ') line <> encodeUtf8 key <> ": 1", line]
            | otherwise = [line]
    pure (key, ByteString.unlines (concatMap insertBefore numbered))
  where
    isPlainKey line =
        let content = ByteString.dropWhile (== ' ') line
         in ':' `ByteString.elem` content && not ("-" `ByteString.isPrefixOf` content)

completeCatalog :: ByteString
completeCatalog =
    catalogDocument
        <> ByteString.unlines
            [ "server:"
            , "  port: 9000"
            , "frontend:"
            , "  root: \"/srv/hedger-frontend\""
            , "  serviceWorker: true"
            , "  allowedHosts:"
            , "    - hedger.local"
            ]

completeSettings :: ByteString
completeSettings =
    exampleConfig
        <> ByteString.unlines
            [ "  assetClasses:"
            , "    - kind: equity"
            , "      accountPrefixes: [assets:equity]"
            , "      targetPercent: 100"
            ]

requireConfig :: Either Text Config -> IO Config
requireConfig result =
    case result of
        Left message -> assertFailure (show message) >> fail "invalid configuration"
        Right config -> pure config

exampleConfig :: ByteString
exampleConfig =
    ByteString.unlines
        [ "version: 1"
        , ""
        , "journal:"
        , "  path: \"/var/lib/hedger/main.journal\""
        , ""
        , "server:"
        , "  listenAddress: \"0.0.0.0\""
        , "  port: 9000"
        , ""
        , "display:"
        , "  commodity: \"USD\""
        , "  fiscalYearStartMonth: 1"
        , ""
        , "investments:"
        , "  gainMappings:"
        , "    - assetAccount: \"assets:equity\""
        , "      gainAccounts:"
        , "        - \"income:dividend:india\""
        , "        - \"income:dividend:us\""
        ]

malformedSectionConfig :: ByteString
malformedSectionConfig = ByteString.unlines ["version: 1", "server: \"not an object\""]

emptyGainAccountsConfig :: ByteString
emptyGainAccountsConfig =
    ByteString.unlines
        [ "version: 1"
        , "investments:"
        , "  gainMappings:"
        , "    - assetAccount: \"assets:equity:excluded\""
        , "      gainAccounts: []"
        ]

configWithoutInvestments :: ByteString
configWithoutInvestments = ByteString.unlines ["version: 1", "journal:", "  path: fixture.journal"]

assetClassConfig :: ByteString
assetClassConfig =
    ByteString.unlines
        [ "version: 1"
        , "journal:"
        , "  path: fixture.journal"
        , "investments:"
        , "  assetClasses:"
        , "    - kind: equity"
        , "      accountPrefixes: [assets:equity]"
        , "      targetPercent: 45"
        , "    - kind: debt"
        , "      accountPrefixes: [assets:debt]"
        , "      targetPercent: 25"
        , "    - kind: cash"
        , "      accountPrefixes: [assets:cash]"
        , "      targetPercent: 10"
        , "    - kind: gold"
        , "      accountPrefixes: [assets:gold]"
        , "      targetPercent: 5"
        , "    - kind: hybrid"
        , "      accountPrefixes: [assets:hybrid]"
        , "      targetPercent: 5"
        , "    - kind: property"
        , "      accountPrefixes: [assets:property]"
        , "      targetPercent: 5"
        , "    - kind: other"
        , "      accountPrefixes: [assets:other]"
        , "      targetPercent: 5"
        ]

invalidAssetClassKindConfig :: ByteString
invalidAssetClassKindConfig = assetClassConfigWith "kind: commodities"

emptyAssetClassPrefixesConfig :: ByteString
emptyAssetClassPrefixesConfig = assetClassConfigWith "accountPrefixes: []"

duplicateAssetClassPrefixConfig :: ByteString
duplicateAssetClassPrefixConfig =
    ByteString.unlines
        [ "version: 1"
        , "journal:"
        , "  path: fixture.journal"
        , "investments:"
        , "  assetClasses:"
        , "    - kind: equity"
        , "      accountPrefixes: [assets:equity]"
        , "    - kind: debt"
        , "      accountPrefixes: [assets:equity]"
        ]

overlappingAssetClassPrefixConfig :: ByteString
overlappingAssetClassPrefixConfig =
    ByteString.unlines
        [ "version: 1"
        , "journal:"
        , "  path: fixture.journal"
        , "investments:"
        , "  assetClasses:"
        , "    - kind: equity"
        , "      accountPrefixes: [assets:equity]"
        , "    - kind: debt"
        , "      accountPrefixes: [assets:equity:india]"
        ]

invalidAssetClassTargetTotalConfig :: ByteString
invalidAssetClassTargetTotalConfig = assetClassConfigWithTarget "targetPercent: 75"

assetClassConfigWithTarget :: ByteString -> ByteString
assetClassConfigWithTarget setting =
    ByteString.unlines
        [ "version: 1"
        , "journal:"
        , "  path: fixture.journal"
        , "investments:"
        , "  assetClasses:"
        , "    - kind: equity"
        , "      accountPrefixes: [assets:equity]"
        , "      " <> setting
        ]

assetClassConfigWith :: ByteString -> ByteString
assetClassConfigWith setting =
    ByteString.unlines
        [ "version: 1"
        , "journal:"
        , "  path: fixture.journal"
        , "investments:"
        , "  assetClasses:"
        , "    - kind: equity"
        , "      " <> setting
        ]

personalSettings :: ByteString
personalSettings =
    ByteString.unlines
        [ "version: 1"
        , "display:"
        , "  commodity: \"USD\""
        , "  fiscalYearStartMonth: 1"
        , "investments:"
        , "  gainMappings:"
        , "    - assetAccount: \"assets:equity\""
        , "      gainAccounts: [\"income:dividend\"]"
        , "  assetClasses:"
        , "    - kind: equity"
        , "      accountPrefixes: [assets:equity]"
        , "      targetPercent: 100"
        ]

businessSettings :: ByteString
businessSettings =
    ByteString.unlines
        [ "version: 1"
        , "display:"
        , "  commodity: \"EUR\""
        , "  fiscalYearStartMonth: 7"
        ]

withTempConfigDir :: (FilePath -> IO a) -> IO a
withTempConfigDir action = do
    parent <- getTemporaryDirectory
    (path, handle) <- openTempFile parent "hedger-config-XXXXXX"
    hClose handle
    removeFile path
    createDirectory path
    action path `finally` removeDirectoryRecursive path

requireLedgerId :: Text -> LedgerId
requireLedgerId value =
    case mkLedgerId value of
        Right ledgerId -> ledgerId
        Left problem -> error (Text.unpack problem)

appliesReferencedSettings :: IO ()
appliesReferencedSettings = withTempConfigDir $ \directory -> do
    ByteString.writeFile (directory </> "personal.settings.yaml") personalSettings
    ByteString.writeFile (directory </> "business.settings.yaml") businessSettings
    ByteString.writeFile (directory </> "catalog.yaml") catalogDocument
    catalog <-
        either (assertFailure . Text.unpack) pure
            =<< loadCatalogFile (directory </> "catalog.yaml")
    let Just personal = Map.lookup (requireLedgerId "personal") catalog.ledgers
    assertEqual "personal commodity" "USD" personal.ledgerConfig.defaultDisplayCommodity
    assertEqual
        "personal fiscal month"
        1
        (monthOfYearValue personal.ledgerConfig.fiscalYearStartMonth)
    case Investment.mappingForAccount "assets:equity" personal.ledgerConfig.investmentMappings of
        Nothing -> assertFailure "expected equity gain mapping"
        Just mapping ->
            assertEqual
                "personal gain accounts"
                ["income:dividend"]
                (Investment.accountNameText . (.account) <$> mapping.performanceAccounts)
    assertEqual
        "personal asset class"
        Investment.Equity
        ( Investment.assetClassForAccount
            "assets:equity:holding"
            personal.ledgerConfig.assetClassMappings
        )

resolvesRelativePathsAcrossCwd :: IO ()
resolvesRelativePathsAcrossCwd = withTempConfigDir $ \directory -> do
    let base = directory </> "base"
    createDirectory base
    ByteString.writeFile (base </> "personal.settings.yaml") personalSettings
    ByteString.writeFile (base </> "business.settings.yaml") businessSettings
    ByteString.writeFile (base </> "personal.journal") "2024-01-01 open assets:cash\n"
    ByteString.writeFile (base </> "catalog.yaml") catalogDocument
    result <- loadCatalogFile (base </> "catalog.yaml")
    case result of
        Left problem -> assertFailure (Text.unpack problem)
        Right catalog -> do
            let Just personal = Map.lookup (requireLedgerId "personal") catalog.ledgers
            assertEqual
                "journal path"
                (base </> "personal.journal")
                (Text.unpack personal.ledgerConfig.journalPath)

rejectsMissingSettingsFile :: IO ()
rejectsMissingSettingsFile = withTempConfigDir $ \directory -> do
    ByteString.writeFile (directory </> "catalog.yaml") catalogDocument
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem -> do
            assertBool "mentions ledger id" ("personal" `Text.isInfixOf` problem)
            assertBool
                "mentions resolved path"
                ( Text.pack (directory </> "personal.settings.yaml")
                    `Text.isInfixOf` problem
                )
        Right _ -> assertFailure "expected failure"

rejectsMalformedSettings :: IO ()
rejectsMalformedSettings = withTempConfigDir $ \directory -> do
    ByteString.writeFile (directory </> "personal.settings.yaml") "display: ["
    ByteString.writeFile (directory </> "catalog.yaml") catalogDocument
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem -> do
            assertBool "mentions ledger id" ("personal" `Text.isInfixOf` problem)
            assertBool
                "mentions resolved path"
                ( Text.pack (directory </> "personal.settings.yaml")
                    `Text.isInfixOf` problem
                )
        Right _ -> assertFailure "expected failure"

rejectsWrongSettingsVersion :: IO ()
rejectsWrongSettingsVersion = withTempConfigDir $ \directory -> do
    ByteString.writeFile
        (directory </> "personal.settings.yaml")
        "version: 2\ndisplay:\n  commodity: USD\n"
    ByteString.writeFile (directory </> "catalog.yaml") catalogDocument
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem -> do
            assertBool "mentions ledger id" ("personal" `Text.isInfixOf` problem)
            assertBool
                "mentions resolved path"
                ( Text.pack (directory </> "personal.settings.yaml")
                    `Text.isInfixOf` problem
                )
        Right _ -> assertFailure "expected failure"

rejectsDeploymentKeysInSettings :: IO ()
rejectsDeploymentKeysInSettings = withTempConfigDir $ \directory -> do
    ByteString.writeFile
        (directory </> "personal.settings.yaml")
        ( ByteString.unlines
            [ "version: 1"
            , "journalPath: x.journal"
            , "display:"
            , "  commodity: USD"
            ]
        )
    ByteString.writeFile (directory </> "catalog.yaml") catalogDocument
    result <- loadCatalogFile (directory </> "catalog.yaml")
    assertBool "deployment keys rejected" (isLeft result)

rejectsBlankConfigPath :: IO ()
rejectsBlankConfigPath = withTempConfigDir $ \directory -> do
    let content =
            ByteString.unlines
                [ "version: 3"
                , "ledgers:"
                , "  - id: personal"
                , "    label: Personal"
                , "    journalPath: personal.journal"
                , "    configPath: \"\""
                ]
    ByteString.writeFile (directory </> "catalog.yaml") content
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem ->
            assertBool
                "blank config path error"
                ("A non-empty config path is required." `Text.isInfixOf` problem)
        Right _ -> assertFailure "expected failure"

rejectsWhitespaceJournalPath :: IO ()
rejectsWhitespaceJournalPath = withTempConfigDir $ \directory -> do
    let content =
            ByteString.unlines
                [ "version: 3"
                , "ledgers:"
                , "  - id: personal"
                , "    label: Personal"
                , "    journalPath: \"   \""
                , "    configPath: personal.settings.yaml"
                ]
    ByteString.writeFile (directory </> "catalog.yaml") content
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem ->
            assertBool
                "whitespace journal path error"
                ("A non-empty journal path is required." `Text.isInfixOf` problem)
        Right _ -> assertFailure "expected failure"

rejectsMixedLedgerKeys :: IO ()
rejectsMixedLedgerKeys =
    assertBool
        "mixed ledger keys rejected"
        (isLeft (decodeCatalogFileConfig mixedLedgerDocument))

mixedLedgerDocument :: ByteString
mixedLedgerDocument =
    ByteString.unlines
        [ "version: 3"
        , "ledgers:"
        , "  - id: personal"
        , "    label: Personal"
        , "    journalPath: personal.journal"
        , "    configPath: personal.settings.yaml"
        , "    display:"
        , "      commodity: USD"
        ]

writeCatalogLedgerFiles :: FilePath -> IO ()
writeCatalogLedgerFiles directory = do
    ByteString.writeFile (directory </> "personal.settings.yaml") personalSettings
    ByteString.writeFile (directory </> "business.settings.yaml") businessSettings

writeCleanupWorker :: FilePath -> IO ()
writeCleanupWorker directory =
    ByteString.writeFile
        (directory </> "sw-cleanup.js")
        "self.addEventListener('install', () => {});\n"

frontendBlock :: FilePath -> [ByteString] -> ByteString
frontendBlock directory extraSettings =
    ByteString.unlines $
        [ "frontend:"
        , "  root: \"" <> encodeUtf8 (Text.pack directory) <> "\""
        ]
            <> extraSettings

loadsFrontendDefaults :: IO ()
loadsFrontendDefaults = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    ByteString.writeFile
        (directory </> "catalog.yaml")
        (catalogDocument <> frontendBlock directory [])
    catalog <-
        either (assertFailure . Text.unpack) pure
            =<< loadCatalogFile (directory </> "catalog.yaml")
    assertEqual
        "frontend defaults"
        (Just (FrontendConfig (Text.pack directory) True []))
        catalog.frontend

loadsFrontendSettings :: IO ()
loadsFrontendSettings = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    writeCleanupWorker directory
    ByteString.writeFile
        (directory </> "catalog.yaml")
        ( catalogDocument
            <> frontendBlock
                directory
                [ "  serviceWorker: false"
                , "  allowedHosts: [hedger.test, localhost]"
                ]
        )
    catalog <-
        either (assertFailure . Text.unpack) pure
            =<< loadCatalogFile (directory </> "catalog.yaml")
    assertEqual
        "explicit frontend"
        (Just (FrontendConfig (Text.pack directory) False ["hedger.test", "localhost"]))
        catalog.frontend

omitsFrontend :: IO ()
omitsFrontend = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    ByteString.writeFile (directory </> "catalog.yaml") catalogDocument
    catalog <-
        either (assertFailure . Text.unpack) pure
            =<< loadCatalogFile (directory </> "catalog.yaml")
    assertEqual "API-only frontend" Nothing catalog.frontend

appliesFrontendOverride :: IO ()
appliesFrontendOverride = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    let overrideRoot = directory </> "override-dist"
        overrideText = Text.pack overrideRoot
    createDirectory overrideRoot
    writeCleanupWorker overrideRoot
    ByteString.writeFile
        (directory </> "catalog.yaml")
        ( catalogDocument
            <> frontendBlock
                directory
                [ "  serviceWorker: false"
                , "  allowedHosts: [file.test]"
                ]
        )
    configured <-
        either (assertFailure . Text.unpack) pure
            =<< loadCatalogFileWithFrontendRoot
                (Just overrideText)
                (directory </> "catalog.yaml")
    assertEqual
        "override keeps other frontend settings"
        (Just (FrontendConfig overrideText False ["file.test"]))
        configured.frontend
    ByteString.writeFile
        (directory </> "api-only.yaml")
        catalogDocument
    enabled <-
        either (assertFailure . Text.unpack) pure
            =<< loadCatalogFileWithFrontendRoot
                (Just overrideText)
                (directory </> "api-only.yaml")
    assertEqual
        "override enables defaults in API-only catalog"
        (Just (FrontendConfig overrideText True []))
        enabled.frontend

parsesFrontendOption :: IO ()
parsesFrontendOption = do
    assertEqual
        "parsed frontend root"
        (Right ("catalog.yaml", Just "/srv/hedger"))
        ( parseCatalogOptions
            ["--config", "catalog.yaml", "--frontend-root", "/srv/hedger"]
        )
    assertEqual
        "omitted frontend root"
        (Right ("catalog.yaml", Nothing))
        (parseCatalogOptions ["--config", "catalog.yaml"])
    assertBool
        "config remains required"
        (isLeft (parseCatalogOptions ["--frontend-root", "/srv/hedger"]))

rejectsFrontendInLedgerSettings :: IO ()
rejectsFrontendInLedgerSettings = withTempConfigDir $ \directory -> do
    ByteString.writeFile
        (directory </> "personal.settings.yaml")
        (personalSettings <> "frontend:\n  root: /srv/hedger\n")
    ByteString.writeFile (directory </> "business.settings.yaml") businessSettings
    ByteString.writeFile (directory </> "catalog.yaml") catalogDocument
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem ->
            assertBool "names frontend" ("frontend" `Text.isInfixOf` problem)
        Right _ -> assertFailure "expected failure"

rejectsFrontendInCatalogLedger :: IO ()
rejectsFrontendInCatalogLedger = do
    let document =
            ByteString.unlines
                [ "version: 3"
                , "ledgers:"
                , "  - id: personal"
                , "    label: Personal"
                , "    journalPath: personal.journal"
                , "    configPath: personal.settings.yaml"
                , "    frontend:"
                , "      root: /srv/hedger"
                ]
    case decodeCatalogFileConfig document of
        Left problem ->
            assertBool "names frontend ledger key" ("frontend" `Text.isInfixOf` problem)
        Right _ -> assertFailure "expected failure"

rejectsFrontendInVersionOneSettings :: IO ()
rejectsFrontendInVersionOneSettings = do
    let document =
            ByteString.unlines
                [ "version: 1"
                , "journal:"
                , "  path: fixture.journal"
                , "frontend:"
                , "  root: /srv/hedger"
                ]
    case parseConfig (Just document) [] of
        Left problem ->
            assertBool "names frontend setting" ("frontend" `Text.isInfixOf` problem)
        Right _ -> assertFailure "expected failure"

rejectsInvalidFrontendRoots :: IO ()
rejectsInvalidFrontendRoots = withTempConfigDir $ \directory -> do
    let writeRoot name root =
            ByteString.writeFile
                (directory </> name)
                ( catalogDocument
                    <> ByteString.unlines
                        [ "frontend:"
                        , "  root: \"" <> encodeUtf8 root <> "\""
                        ]
                )
        assertRejected name needle = do
            result <- loadCatalogFile (directory </> name)
            case result of
                Left problem ->
                    assertBool
                        ("mentions " <> Text.unpack needle)
                        (needle `Text.isInfixOf` problem)
                Right _ -> assertFailure "expected failure"
    writeRoot "relative.yaml" "relative/dist"
    assertRejected "relative.yaml" "absolute path"
    writeRoot "blank.yaml" "   "
    assertRejected "blank.yaml" "non-empty frontend root"
    writeCatalogLedgerFiles directory
    ByteString.writeFile (directory </> "catalog.yaml") catalogDocument
    overrideResult <-
        loadCatalogFileWithFrontendRoot (Just "relative/override") (directory </> "catalog.yaml")
    case overrideResult of
        Left problem ->
            assertBool "override must be absolute" ("absolute path" `Text.isInfixOf` problem)
        Right _ -> assertFailure "expected failure"

rejectsInvalidAllowedHosts :: IO ()
rejectsInvalidAllowedHosts = withTempConfigDir $ \directory -> do
    let document =
            catalogDocument
                <> frontendBlock directory ["  allowedHosts: [\"bad host\"]"]
    ByteString.writeFile (directory </> "catalog.yaml") document
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem ->
            assertBool "rejects whitespace in host" ("whitespace" `Text.isInfixOf` problem)
        Right _ -> assertFailure "expected failure"

rejectsLeadingZerosAndInvalidIpv6 :: IO ()
rejectsLeadingZerosAndInvalidIpv6 = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    mapM_
        (assertInvalidAllowedHost directory)
        [ "host:01"
        , "host:080"
        , "[::1]:01"
        , "[::1]:080"
        , "01.2.3.4"
        , "256.0.0.1"
        , "1.2.3.04"
        , "[::1::2]"
        , "[1::2::3]"
        , "[1.2.3.4::]"
        , "[::1.2.3.4:2]"
        , "[1.2.3.4::1]"
        , "[::ffff:192.0.02.1]"
        , "[1:2:3:4:5:6:7:8::]"
        , "[::1:2:3:4:5:6:7:8]"
        ]

rejectsInvalidListenAddresses :: IO ()
rejectsInvalidListenAddresses = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    mapM_
        (assertInvalidListenAddress directory)
        ["[::1]", "[2001:db8::1]", "*4", "*6", "host:80", "::1::2"]

acceptsBareListenAddresses :: IO ()
acceptsBareListenAddresses = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    mapM_ (assertValidListenAddress directory) ["127.0.0.1", "localhost", "::1", "::", "*"]

assertInvalidListenAddress :: FilePath -> Text -> IO ()
assertInvalidListenAddress directory address = do
    writeListenCatalog directory address
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem -> do
            assertBool "names listenAddress" ("listenAddress" `Text.isInfixOf` problem)
        Right _ -> assertFailure ("expected failure for listen address " <> Text.unpack address)

assertValidListenAddress :: FilePath -> Text -> IO ()
assertValidListenAddress directory address = do
    writeListenCatalog directory address
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem -> assertFailure (Text.unpack problem)
        Right catalog ->
            assertEqual
                "normalized listen address"
                (Text.toLower address)
                catalog.listenAddress

writeListenCatalog :: FilePath -> Text -> IO ()
writeListenCatalog directory address =
    ByteString.writeFile
        (directory </> "catalog.yaml")
        ( catalogDocument
            <> ByteString.unlines
                [ "server:"
                , "  listenAddress: \"" <> encodeUtf8 address <> "\""
                ]
        )

rejectsMissingCleanupWorker :: IO ()
rejectsMissingCleanupWorker = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    ByteString.writeFile
        (directory </> "catalog.yaml")
        (catalogDocument <> frontendBlock directory ["  serviceWorker: false"])
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem ->
            assertBool "mentions cleanup worker" ("sw-cleanup.js" `Text.isInfixOf` problem)
        Right _ -> assertFailure "expected missing cleanup worker failure"

rejectsEscapingCleanupWorker :: IO ()
rejectsEscapingCleanupWorker = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    let dist = directory </> "dist"
        secret = directory </> "secret-worker.js"
    createDirectory dist
    ByteString.writeFile secret "self.addEventListener('install', () => {});\n"
    createFileLink secret (dist </> "sw-cleanup.js")
    ByteString.writeFile
        (directory </> "catalog.yaml")
        ( catalogDocument
            <> ByteString.unlines
                [ "frontend:"
                , "  root: \"" <> encodeUtf8 (Text.pack dist) <> "\""
                , "  serviceWorker: false"
                ]
        )
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem ->
            assertBool "mentions containment" ("contained" `Text.isInfixOf` problem)
        Right _ -> assertFailure "expected escaping cleanup worker failure"

rejectsDirectoryCleanupWorker :: IO ()
rejectsDirectoryCleanupWorker = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    createDirectory (directory </> "sw-cleanup.js")
    ByteString.writeFile
        (directory </> "catalog.yaml")
        (catalogDocument <> frontendBlock directory ["  serviceWorker: false"])
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem ->
            assertBool "requires regular file" ("regular file" `Text.isInfixOf` problem)
        Right _ -> assertFailure "expected directory cleanup worker failure"

rejectsUnreadableCleanupWorker :: IO ()
rejectsUnreadableCleanupWorker = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    let cleanup = directory </> "sw-cleanup.js"
    writeCleanupWorker directory
    ByteString.writeFile
        (directory </> "catalog.yaml")
        (catalogDocument <> frontendBlock directory ["  serviceWorker: false"])
    setPermissions cleanup (setOwnerReadable False emptyPermissions)
    directRead <- try (ByteString.readFile cleanup) :: IO (Either IOException ByteString)
    result <- loadCatalogFile (directory </> "catalog.yaml")
    setPermissions
        cleanup
        (setOwnerReadable True (setOwnerWritable True emptyPermissions))
    case directRead of
        Right _ -> pure ()
        Left _ -> case result of
            Left problem ->
                assertBool "requires readable file" ("not readable" `Text.isInfixOf` problem)
            Right _ -> assertFailure "expected unreadable cleanup worker failure"

rejectsUnknownFrontendKey :: IO ()
rejectsUnknownFrontendKey = withTempConfigDir $ \directory -> do
    let document =
            catalogDocument
                <> frontendBlock directory ["  unknownFeature: true"]
    case decodeCatalogFileConfig document of
        Left problem ->
            assertBool
                "names nested unknown key"
                ("frontend.unknownFeature" `Text.isInfixOf` problem)
        Right _ -> assertFailure "expected failure"

rejectsControlCharsInRoot :: IO ()
rejectsControlCharsInRoot = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    ByteString.writeFile
        (directory </> "catalog.yaml")
        ( catalogDocument
            <> ByteString.unlines
                [ "frontend:"
                , "  root: \"/srv/hedger\\nroot\""
                ]
        )
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem ->
            assertBool "mentions control characters" ("control characters" `Text.isInfixOf` problem)
        Right _ -> assertFailure "expected failure"

loadsBlockStyleAllowedHosts :: IO ()
loadsBlockStyleAllowedHosts = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    let hosts =
            [ "Hedger.Test"
            , "hedger.test:8443"
            , "[::1]"
            , "[2001:db8::1]:443"
            , "[1:2:3:4:5:6:7:8]"
            , "[::ffff:192.0.2.1]"
            , "[::192.0.2.1]"
            , "[2001:db8::192.0.2.1]"
            , "localhost"
            , "127.0.0.1"
            ]
        block =
            ByteString.unlines $
                [ "frontend:"
                , "  root: \"" <> encodeUtf8 (Text.pack directory) <> "\""
                , "  allowedHosts:"
                ]
                    <> fmap
                        (\host -> "    - \"" <> encodeUtf8 host <> "\"")
                        hosts
    ByteString.writeFile (directory </> "catalog.yaml") (catalogDocument <> block)
    catalog <-
        either (assertFailure . Text.unpack) pure
            =<< loadCatalogFile (directory </> "catalog.yaml")
    assertEqual
        "block allowed hosts"
        (Just (FrontendConfig (Text.pack directory) True hosts))
        catalog.frontend

rejectsMalformedAllowedHosts :: IO ()
rejectsMalformedAllowedHosts = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    let invalidHosts =
            [ "host:abc"
            , "host:0"
            , "host:65536"
            , "host:99999"
            , "host:123456"
            , "host:+80"
            , "host: 80"
            , "::1"
            , "[::1"
            , "[::1]]"
            , "[::1]:abc"
            , "[::1]:0"
            , "[::1]:65536"
            , "bad host"
            , "bad_host.test"
            , "example..com"
            , "-bad.test"
            , "bad-.test"
            , "https://example.com"
            , "user@example.com"
            , "example.com/path"
            , "[:::]"
            , "[1:2]"
            , "[gg::1]"
            , "host:\xFF11\xFF12\xFF13"
            , "HOST:80:90"
            ]
    mapM_ (assertInvalidAllowedHost directory) invalidHosts

assertInvalidAllowedHost :: FilePath -> Text -> IO ()
assertInvalidAllowedHost directory host = do
    let document =
            catalogDocument
                <> ByteString.unlines
                    [ "frontend:"
                    , "  root: \"" <> encodeUtf8 (Text.pack directory) <> "\""
                    , "  allowedHosts:"
                    , "    - \"" <> encodeUtf8 host <> "\""
                    ]
    ByteString.writeFile (directory </> "catalog.yaml") document
    result <- loadCatalogFile (directory </> "catalog.yaml")
    case result of
        Left problem -> do
            assertBool
                ("names entry " <> Text.unpack host)
                ("Invalid allowedHosts entry" `Text.isInfixOf` problem)
            assertBool
                ("names invalid host " <> Text.unpack host)
                (encodeUtf8 host `ByteString.isInfixOf` encodeUtf8 problem)
        Right _ -> assertFailure ("expected failure for " <> Text.unpack host)

loadsCatalogCliGlue :: IO ()
loadsCatalogCliGlue = withTempConfigDir $ \directory -> do
    writeCatalogLedgerFiles directory
    writeCleanupWorker directory
    let catalogPath = directory </> "catalog.yaml"
        overrideRoot = directory </> "override-dist"
        overrideText = Text.pack overrideRoot
    createDirectory overrideRoot
    writeCleanupWorker overrideRoot
    ByteString.writeFile
        catalogPath
        ( catalogDocument
            <> frontendBlock
                directory
                [ "  serviceWorker: false"
                , "  allowedHosts: [file.test]"
                ]
        )
    configured <-
        either (assertFailure . Text.unpack) pure
            =<< parseAndLoadCatalog
                ["--config", Text.pack catalogPath, "--frontend-root", overrideText]
    assertEqual
        "CLI override through glue"
        (Just (FrontendConfig overrideText False ["file.test"]))
        configured.frontend
    plainConfig <-
        either (assertFailure . Text.unpack) pure
            =<< parseAndLoadCatalog ["--config", Text.pack catalogPath]
    assertEqual
        "CLI without override"
        (Just (FrontendConfig (Text.pack directory) False ["file.test"]))
        plainConfig.frontend
    invalid <-
        parseAndLoadCatalog
            ["--config", Text.pack catalogPath, "--frontend-root", "relative"]
    assertBool "relative override rejected" (isLeft invalid)
