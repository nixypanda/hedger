module Hedger.Interface.HTTP.StaticSpec (
    staticSpec,
) where

import Control.Exception (bracket)
import Data.Aeson (Value (..), decode)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Char qualified as Char
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TextEncoding
import Network.HTTP.Types qualified as HTTP
import Network.Socket (Family (AF_INET), SockAddr (SockAddrInet), Socket, SocketType (Stream))
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as SocketByteString
import Network.Wai (Application)
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Test (SResponse (..), defaultRequest, request, runSession, setPath)
import System.Directory qualified as Directory
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Read (readMaybe)

import Hedger.Config (
    Catalog (..),
    FrontendConfig (..),
    LedgerConfig (..),
    Port,
    mkLedgerId,
    mkPort,
 )
import Hedger.Infrastructure.SnapshotStore (SnapshotStore, newSnapshotStore, reloadSnapshot)
import Hedger.Interface.HTTP.Core.Errors (ErrorEnvelope (..), ErrorPayload (..))
import Hedger.Runtime.Internal.Server (makeCatalogApplication)
import Hedger.TestHelpers (
    configuration,
    loadedStore,
    withTemporaryDirectory,
    withTemporaryJournal,
 )

staticSpec :: TestTree
staticSpec =
    testGroup
        "static frontend"
        [ testCase "keeps API ownership and JSON error envelopes" apiOwnership
        , testCase "normalizes API 404 and 405 errors with exact envelopes" apiErrorEnvelopes
        , testCase "stays API-only without a frontend configuration" apiOnlyMode
        , testCase
            "serves index and assets with headers and strict cache policy"
            servesHeadersAndCache
        , testCase "rejects wrong static methods with Allow header" rejectsWrongStaticMethods
        , testCase "falls back to the SPA shell only for HTML navigation" spaFallbackPolicy
        , testCase
            "returns explicit 404s for missing assets and directories"
            missingAndDirectoryResponses
        , testCase "rejects unsafe paths including encoded and raw variants" rejectsUnsafePaths
        , testCase "rejects symlink escapes for files, directories, and index" rejectsSymlinkEscapes
        , testCase
            "returns 404s for missing roots, missing index, and dotfiles"
            missingRootAndDotfiles
        , testCase
            "serves normal and cleanup workers with exact headers and MIME"
            serviceWorkerSelection
        , testCase "enforces allowed hosts with consistent denial responses" allowedHostsEnforcement
        , testCase "adds validated unique request IDs everywhere" requestIdsEverywhere
        , testCase
            "preserves conditional, range, and compression behavior"
            preservesHttpSemantics
        , testCase
            "handles multi-range, malformed, and If-Range requests safely"
            rangeAndIfRangeEdgeCases
        , testCase "serves HEAD consistently across static frontend responses" headCoverage
        , testCase
            "forces cleanup worker JavaScript MIME through symlink targets"
            cleanupWorkerSymlinkMime
        , testCase "keeps SSE API streams uncompressed and chunked" sseStreamsUncompressed
        , testCase
            "honors Last-Event-ID state resumption and invalid headers"
            sseLastEventIdBehavior
        ]

readPublicFile :: FilePath -> IO ByteString
readPublicFile name =
    ByteString.readFile ("../frontend-web/public" </> name)

withFixtureRoot :: (FilePath -> IO a) -> IO a
withFixtureRoot action =
    withTemporaryDirectory "hedger-static-XXXXXX" $ \root -> do
        Directory.createDirectory (root </> "assets")
        ByteString.writeFile (root </> "index.html") indexHtml
        ByteString.writeFile (root </> "assets" </> "index-oAQmsrTD.js") assetJs
        ByteString.writeFile (root </> "assets" </> "index-ab-cdefg.js") dashHashJs
        ByteString.writeFile (root </> "assets" </> "plain-file.js") plainFileJs
        ByteString.writeFile (root </> "assets" </> "file-a.css") cssAsset
        ByteString.writeFile (root </> "assets" </> "application-configuration.css") cssAsset
        ByteString.writeFile (root </> "assets" </> "logo.svg") svgAsset
        ByteString.writeFile (root </> "assets" </> "index-oAQmsrTD.js.map") mapAsset
        ByteString.writeFile (root </> "assets" </> "index-oAQmsrTD.map") mapAsset
        ByteString.writeFile (root </> "manifest.webmanifest") "{}\n"
        ByteString.writeFile (root </> "icon.svg") "<svg xmlns=\"http://www.w3.org/2000/svg\"/>\n"
        readPublicFile "sw.js" >>= ByteString.writeFile (root </> "sw.js")
        readPublicFile "sw-cleanup.js" >>= ByteString.writeFile (root </> "sw-cleanup.js")
        ByteString.writeFile (root </> "hedger-config.js") staleRuntimeConfig
        action root

withFrontendApp :: Bool -> (FilePath -> Application -> IO a) -> IO a
withFrontendApp serviceWorker action =
    withFixtureRoot $ \root -> do
        let frontend = FrontendConfig (Text.pack root) serviceWorker []
        action root (catalogApplicationFor (Just frontend))

withLoadedFrontend :: FrontendConfig -> (Application -> IO a) -> IO a
withLoadedFrontend frontend action = do
    store <- loadedStore
    ledgerId <- either (fail . Text.unpack) pure (mkLedgerId "personal")
    let ledger = LedgerConfig "Personal" configuration
        catalog =
            Catalog
                { defaultLedger = Just ledgerId
                , ledgers = Map.fromList [(ledgerId, ledger)]
                , ledgerOrder = [ledgerId]
                , listenAddress = "127.0.0.1"
                , listenPort = testPort
                , frontend = Just frontend
                }
        registry = Map.fromList [(ledgerId, (ledger, store))]
    action (makeCatalogApplication catalog registry)

testPort :: Port
testPort = either (error . Text.unpack) id (mkPort 8080)

catalogApplicationFor :: Maybe FrontendConfig -> Application
catalogApplicationFor frontend =
    let catalog =
            Catalog
                { defaultLedger = Nothing
                , ledgers = Map.empty
                , ledgerOrder = []
                , listenAddress = "127.0.0.1"
                , listenPort = testPort
                , frontend = frontend
                }
     in makeCatalogApplication catalog Map.empty

indexHtml :: ByteString
indexHtml =
    ByteString8.unlines
        [ "<!doctype html>"
        , "<html><body>"
        , "  <script src=\"/hedger-config.js\"></script>"
        , "  <div id=\"app\">HEDGER_SHELL</div>"
        , "</body></html>"
        ]

assetJs :: ByteString
assetJs = "console.log('hedger-asset');\n"

dashHashJs :: ByteString
dashHashJs = "console.log('dash-hash');\n"

plainFileJs :: ByteString
plainFileJs = "console.log('plain-file');\n"

cssAsset :: ByteString
cssAsset = "body { color: #123456; }\n"

svgAsset :: ByteString
svgAsset = "<svg xmlns=\"http://www.w3.org/2000/svg\"/>\n"

mapAsset :: ByteString
mapAsset = "{}\n"

staleRuntimeConfig :: ByteString
staleRuntimeConfig = "window.__HEDGER_CONFIG__ = {\"serviceWorker\":\"stale\"};\n"

runtimeConfigEnabled :: ByteString
runtimeConfigEnabled = "window.__HEDGER_CONFIG__ = {\"serviceWorker\":true};\n"

runtimeConfigDisabled :: ByteString
runtimeConfigDisabled = "window.__HEDGER_CONFIG__ = {\"serviceWorker\":false};\n"

runRequest ::
    Application ->
    ByteString ->
    ByteString ->
    [(HTTP.HeaderName, ByteString)] ->
    IO SResponse
runRequest app method path headers = do
    let baseRequest =
            (defaultRequest{Wai.requestMethod = method})
                { Wai.requestHeaders = headers
                }
        requestValue = setPath baseRequest path
    runSession (request requestValue) app

getRequest :: Application -> ByteString -> [(HTTP.HeaderName, ByteString)] -> IO SResponse
getRequest app path = runRequest app HTTP.methodGet path

headRequest :: Application -> ByteString -> [(HTTP.HeaderName, ByteString)] -> IO SResponse
headRequest app path = runRequest app HTTP.methodHead path

htmlAccept :: (HTTP.HeaderName, ByteString)
htmlAccept = (HTTP.hAccept, "text/html")

browserAccept :: (HTTP.HeaderName, ByteString)
browserAccept =
    ( HTTP.hAccept
    , "text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,*/*;q=0.8"
    )

jsonAccept :: (HTTP.HeaderName, ByteString)
jsonAccept = (HTTP.hAccept, "application/json")

responseHeader :: HTTP.HeaderName -> SResponse -> Maybe ByteString
responseHeader name response = lookup name response.simpleHeaders

responseHeadersNamed :: HTTP.HeaderName -> SResponse -> [ByteString]
responseHeadersNamed name response =
    [value | (headerName, value) <- response.simpleHeaders, headerName == name]

assertHeaderValue :: HTTP.HeaderName -> ByteString -> SResponse -> IO ()
assertHeaderValue name expected response =
    assertEqual ("header " <> show name) (Just expected) (responseHeader name response)

assertHeaderAbsent :: HTTP.HeaderName -> SResponse -> IO ()
assertHeaderAbsent name response =
    assertEqual ("absent header " <> show name) Nothing (responseHeader name response)

assertStatus :: HTTP.Status -> SResponse -> IO ()
assertStatus expected response =
    assertEqual "status" expected response.simpleStatus

assertBodyLiteral :: ByteString -> SResponse -> IO ()
assertBodyLiteral expected response =
    assertEqual "body" (LazyByteString.fromStrict expected) response.simpleBody

assertBodyFragment :: ByteString -> ByteString -> IO ()
assertBodyFragment needle body =
    assertBool ("body contains " <> show needle) (needle `ByteString.isInfixOf` body)

assertBodyContains :: ByteString -> SResponse -> IO ()
assertBodyContains needle response =
    assertBodyFragment needle (LazyByteString.toStrict response.simpleBody)

assertBodyExcludes :: ByteString -> SResponse -> IO ()
assertBodyExcludes needle response =
    assertBool
        ("body excludes " <> show needle)
        (not (needle `ByteString.isInfixOf` LazyByteString.toStrict response.simpleBody))

assertContentType :: ByteString -> SResponse -> IO ()
assertContentType expected response =
    assertHeaderValue HTTP.hContentType expected response

assertRequestIdHeader :: SResponse -> IO ByteString
assertRequestIdHeader response =
    case responseHeader "X-Request-ID" response of
        Just value -> do
            assertBool "non-empty request ID" (not (ByteString.null value))
            pure value
        Nothing -> assertFailure "missing X-Request-ID" >> fail "missing"

assertErrorEnvelope ::
    HTTP.Status ->
    Text.Text ->
    Text.Text ->
    Text.Text ->
    SResponse ->
    IO ()
assertErrorEnvelope expectedStatus code message requestId response = do
    assertStatus expectedStatus response
    assertHeaderValue HTTP.hContentType "application/json; charset=utf-8" response
    assertHeaderValue "X-Request-ID" (TextEncoding.encodeUtf8 requestId) response
    let expected =
            Aeson.toJSON
                ( ErrorEnvelope
                    ErrorPayload
                        { code = code
                        , message = message
                        , requestId = requestId
                        , details = Nothing
                        }
                )
    assertEqual
        "exact error envelope"
        (Just expected)
        (decode response.simpleBody :: Maybe Value)

assertGeneratedErrorEnvelope ::
    HTTP.Status ->
    Text.Text ->
    Text.Text ->
    SResponse ->
    IO Text.Text
assertGeneratedErrorEnvelope expectedStatus code message response = do
    headerValue <- assertRequestIdHeader response
    requestId <-
        either (const (assertFailure "non-UTF8 X-Request-ID" >> fail "utf8")) pure $
            TextEncoding.decodeUtf8' headerValue
    assertErrorEnvelope expectedStatus code message requestId response
    pure requestId

assertValidEtag :: ByteString -> IO ()
assertValidEtag etag =
    let valid =
            case ByteString.unpack etag of
                quoteOpen : rest
                    | quoteOpen == 34 && not (null rest) ->
                        case reverse rest of
                            quoteClose : body
                                | quoteClose == 34 && length body == 32 ->
                                    all isHexByte body
                            _ -> False
                _ -> False
        isHexByte byte =
            (byte >= 48 && byte <= 57)
                || (byte >= 97 && byte <= 102)
     in assertBool ("valid quoted lowercase hex ETag: " <> show etag) valid

assertUuid :: ByteString -> IO ()
assertUuid raw =
    let text = ByteString8.unpack raw
        isHex character =
            (character >= '0' && character <= '9')
                || (character >= 'a' && character <= 'f')
        validChar index character =
            if index `elem` [8, 13, 18, 23]
                then character == '-'
                else isHex character
     in assertBool
            ("UUID format: " <> Text.unpack (TextEncoding.decodeUtf8Lenient raw))
            (length text == 36 && and (zipWith validChar [0 :: Int ..] text))

apiOwnership :: IO ()
apiOwnership =
    withFrontendApp True $ \_ app -> do
        root <- getRequest app "/" [htmlAccept]
        assertStatus HTTP.status200 root
        assertBodyContains "HEDGER_SHELL" root
        mapM_
            ( \path -> do
                response <- getRequest app path [htmlAccept]
                _ <-
                    assertGeneratedErrorEnvelope
                        HTTP.status404
                        "not_found"
                        "The API route was not found."
                        response
                assertBodyExcludes "HEDGER_SHELL" response
            )
            ["/api", "/api/", "/api/v1", "/api/unknown"]
        methodError <-
            runRequest
                app
                HTTP.methodPost
                "/api/v1/ledgers"
                [(HTTP.hContentType, "application/json")]
        _ <-
            assertGeneratedErrorEnvelope
                HTTP.status405
                "method_not_allowed"
                "Use GET for this route."
                methodError
        assertHeaderValue "Allow" "GET" methodError
        notApi <- getRequest app "/apifoo" [htmlAccept]
        assertStatus HTTP.status200 notApi
        assertBodyContains "HEDGER_SHELL" notApi
        notApiMethod <- runRequest app HTTP.methodPost "/apifoo" []
        assertStatus HTTP.status405 notApiMethod
        assertHeaderValue "Allow" "GET, HEAD" notApiMethod
        assertContentType "text/plain; charset=utf-8" notApiMethod
        upper <- getRequest app "/API" [jsonAccept]
        assertStatus HTTP.status404 upper
        assertContentType "text/plain; charset=utf-8" upper
        assertBodyLiteral "Not found.\n" upper
        assertBool
            "uppercase /API is not API JSON"
            (not ("\"error\"" `ByteString.isInfixOf` LazyByteString.toStrict upper.simpleBody))
        withWarpServer app $ \port -> do
            (status, headers, body) <-
                rawExchange port "GET" "/api%2Fhealth/live" "hedger.test" []
            assertBool "encoded slash is not API JSON" (status == 400 || status == 404)
            assertRawHeader "Content-Type" "text/plain; charset=utf-8" headers
            assertBool
                "encoded slash body is not JSON"
                (not ("\"error\"" `ByteString.isInfixOf` body))

apiErrorEnvelopes :: IO ()
apiErrorEnvelopes =
    withFixtureRoot $ \root ->
        withLoadedFrontend (FrontendConfig (Text.pack root) True []) $ \app -> do
            missingRoute <- getRequest app "/api/v1/ledgers/personal/unknown" [jsonAccept]
            _ <-
                assertGeneratedErrorEnvelope
                    HTTP.status404
                    "not_found"
                    "Requested API route does not exist."
                    missingRoute
            wrongMethod <-
                runRequest
                    app
                    HTTP.methodPost
                    "/api/v1/ledgers/personal/transactions"
                    [(HTTP.hContentType, "application/json")]
            _ <-
                assertGeneratedErrorEnvelope
                    HTTP.status405
                    "method_not_allowed"
                    "Requested method is not supported for route."
                    wrongMethod
            catalog404 <- getRequest app "/api/v1" [jsonAccept]
            _ <-
                assertGeneratedErrorEnvelope
                    HTTP.status404
                    "not_found"
                    "The API route was not found."
                    catalog404
            assertBodyExcludes "HEDGER_SHELL" catalog404

apiOnlyMode :: IO ()
apiOnlyMode = do
    let app = catalogApplicationFor Nothing
    root <- getRequest app "/" [htmlAccept]
    assertStatus HTTP.status404 root
    assertBodyLiteral "Not found.\n" root
    assertContentType "text/plain; charset=utf-8" root
    asset <- getRequest app "/assets/index-oAQmsrTD.js" [htmlAccept]
    assertStatus HTTP.status404 asset
    configAsset <- getRequest app "/hedger-config.js" []
    assertStatus HTTP.status404 configAsset
    sw <- getRequest app "/sw.js" [htmlAccept]
    assertStatus HTTP.status404 sw
    assertBodyLiteral "Not found.\n" sw
    unknown <- getRequest app "/api/unknown" []
    _ <-
        assertGeneratedErrorEnvelope
            HTTP.status404
            "not_found"
            "The API route was not found."
            unknown
    headRoot <- headRequest app "/" [htmlAccept]
    assertStatus HTTP.status404 headRoot
    assertBodyLiteral ByteString.empty headRoot
    assertContentType "text/plain; charset=utf-8" headRoot
    headSw <- headRequest app "/sw.js" []
    assertStatus HTTP.status404 headSw
    assertBodyLiteral ByteString.empty headSw
    live <- getRequest app "/api/v1/health/live" []
    assertStatus HTTP.status200 live
    assertContentType "application/json; charset=utf-8" live
    assertRequestIdHeader live >>= assertUuid >> pure ()

servesHeadersAndCache :: IO ()
servesHeadersAndCache =
    withFrontendApp True $ \_ app -> do
        asset <- getRequest app "/assets/index-oAQmsrTD.js" []
        assertStatus HTTP.status200 asset
        assertBodyLiteral assetJs asset
        assertContentType "text/javascript" asset
        assertHeaderValue
            HTTP.hCacheControl
            "public, max-age=31536000, immutable"
            asset
        assertHeaderValue "X-Hedger-App" "1" asset
        assertBool "asset has ETag" (responseHeader "ETag" asset /= Nothing)
        assertBool "asset has Last-Modified" (responseHeader "Last-Modified" asset /= Nothing)
        assertRequestIdHeader asset >>= assertUuid >> pure ()
        dashHash <- getRequest app "/assets/index-ab-cdefg.js" []
        assertStatus HTTP.status200 dashHash
        assertBodyLiteral dashHashJs dashHash
        assertContentType "text/javascript" dashHash
        assertHeaderValue
            HTTP.hCacheControl
            "public, max-age=31536000, immutable"
            dashHash
        assertHeaderValue "X-Hedger-App" "1" dashHash
        forEachNoCache app "/assets/plain-file.js" plainFileJs "text/javascript"
        forEachNoCache app "/assets/file-a.css" cssAsset "text/css"
        forEachNoCache app "/assets/application-configuration.css" cssAsset "text/css"
        forEachNoCache app "/assets/logo.svg" svgAsset "image/svg+xml"
        forEachNoCache app "/assets/index-oAQmsrTD.js.map" mapAsset "application/octet-stream"
        forEachNoCache app "/assets/index-oAQmsrTD.map" mapAsset "application/octet-stream"
        manifest <- getRequest app "/manifest.webmanifest" []
        assertStatus HTTP.status200 manifest
        assertBodyLiteral "{}\n" manifest
        assertContentType "application/manifest+json" manifest
        assertHeaderValue HTTP.hCacheControl "no-cache" manifest
        assertHeaderValue "X-Hedger-App" "1" manifest
        icon <- getRequest app "/icon.svg" []
        assertStatus HTTP.status200 icon
        assertContentType "image/svg+xml" icon
        assertHeaderValue HTTP.hCacheControl "no-cache" icon
        assertHeaderValue "X-Hedger-App" "1" icon
        root <- getRequest app "/" []
        assertStatus HTTP.status200 root
        assertBodyLiteral indexHtml root
        assertContentType "text/html" root
        assertHeaderValue HTTP.hCacheControl "no-cache" root
        assertHeaderValue "X-Hedger-App" "1" root
        index <- getRequest app "/index.html" []
        assertStatus HTTP.status200 index
        assertBodyLiteral indexHtml index
        assertContentType "text/html" index
        assertHeaderValue HTTP.hCacheControl "no-cache" index
        assertHeaderValue "X-Hedger-App" "1" index
        configAsset <- getRequest app "/hedger-config.js" []
        assertStatus HTTP.status200 configAsset
        assertBodyLiteral runtimeConfigEnabled configAsset
        assertContentType "text/javascript; charset=utf-8" configAsset
        assertHeaderValue HTTP.hCacheControl "no-cache" configAsset
        assertHeaderValue "X-Hedger-App" "1" configAsset
        assertBodyExcludes "stale" configAsset

forEachNoCache :: Application -> ByteString -> ByteString -> ByteString -> IO ()
forEachNoCache app path expectedBody expectedContentType = do
    response <- getRequest app path []
    assertStatus HTTP.status200 response
    assertBodyLiteral expectedBody response
    assertContentType expectedContentType response
    assertHeaderValue HTTP.hCacheControl "no-cache" response
    assertHeaderValue "X-Hedger-App" "1" response

rejectsWrongStaticMethods :: IO ()
rejectsWrongStaticMethods =
    withFrontendApp True $ \_ app -> do
        postAsset <- runRequest app HTTP.methodPost "/assets/index-oAQmsrTD.js" []
        assertStatus HTTP.status405 postAsset
        assertHeaderValue "Allow" "GET, HEAD" postAsset
        assertContentType "text/plain; charset=utf-8" postAsset
        assertHeaderAbsent "X-Hedger-App" postAsset
        assertRequestIdHeader postAsset >> pure ()
        putRoot <- runRequest app HTTP.methodPut "/" []
        assertStatus HTTP.status405 putRoot
        assertHeaderValue "Allow" "GET, HEAD" putRoot
        deleteIndex <- runRequest app HTTP.methodDelete "/index.html" []
        assertStatus HTTP.status405 deleteIndex
        assertHeaderValue "Allow" "GET, HEAD" deleteIndex
        optionsConfig <- runRequest app HTTP.methodOptions "/hedger-config.js" []
        assertStatus HTTP.status405 optionsConfig
        assertHeaderValue "Allow" "GET, HEAD" optionsConfig

spaFallbackPolicy :: IO ()
spaFallbackPolicy =
    withFrontendApp True $ \_ app -> do
        fallback <- getRequest app "/transactions" [browserAccept]
        assertStatus HTTP.status200 fallback
        assertBodyLiteral indexHtml fallback
        assertContentType "text/html" fallback
        assertHeaderValue HTTP.hCacheControl "no-cache" fallback
        assertHeaderValue "X-Hedger-App" "1" fallback
        trailingSlash <- getRequest app "/transactions/" [htmlAccept]
        assertStatus HTTP.status200 trailingSlash
        assertBodyLiteral indexHtml trailingSlash
        uppercase <- getRequest app "/transactions" [(HTTP.hAccept, "TEXT/HTML;Q=0.5")]
        assertStatus HTTP.status200 uppercase
        params <- getRequest app "/transactions" [(HTTP.hAccept, "text/html;level=1;q=0.2")]
        assertStatus HTTP.status200 params
        fractional <- getRequest app "/transactions" [(HTTP.hAccept, "text/html;q=0.001")]
        assertStatus HTTP.status200 fractional
        xhtml <- getRequest app "/transactions" [(HTTP.hAccept, "application/xhtml+xml")]
        assertStatus HTTP.status200 xhtml
        multipleAccept <-
            getRequest
                app
                "/transactions"
                [(HTTP.hAccept, "application/json"), (HTTP.hAccept, "text/html")]
        assertStatus HTTP.status200 multipleAccept
        forEachNoShell app "/transactions" [jsonAccept] HTTP.status404
        forEachNoShell app "/transactions" [] HTTP.status404
        forEachNoShell app "/transactions" [(HTTP.hAccept, "text/html;q=0.000")] HTTP.status404
        forEachNoShell app "/transactions" [(HTTP.hAccept, "*/*")] HTTP.status404
        forEachNoShell app "/assets/missing.js" [htmlAccept] HTTP.status404
        forEachNoShell app "/missing.js" [htmlAccept] HTTP.status404

forEachNoShell ::
    Application ->
    ByteString ->
    [(HTTP.HeaderName, ByteString)] ->
    HTTP.Status ->
    IO ()
forEachNoShell app path headers expectedStatus = do
    response <- getRequest app path headers
    assertStatus expectedStatus response
    assertContentType "text/plain; charset=utf-8" response
    assertBodyLiteral "Not found.\n" response
    assertBodyExcludes "HEDGER_SHELL" response
    assertHeaderAbsent "X-Hedger-App" response
    assertBool
        "not JSON API error"
        (not ("\"error\"" `ByteString.isInfixOf` LazyByteString.toStrict response.simpleBody))

missingAndDirectoryResponses :: IO ()
missingAndDirectoryResponses =
    withFrontendApp True $ \root app -> do
        Directory.createDirectory (root </> "existing-dir")
        missing <- getRequest app "/assets/missing.js" []
        assertStatus HTTP.status404 missing
        assertContentType "text/plain; charset=utf-8" missing
        assertBodyLiteral "Not found.\n" missing
        assertHeaderAbsent "X-Hedger-App" missing
        assertRequestIdHeader missing >> pure ()
        directory <- getRequest app "/assets/" [htmlAccept]
        assertStatus HTTP.status404 directory
        assertBodyExcludes "HEDGER_SHELL" directory
        assertBodyExcludes "index-oAQmsrTD.js" directory
        directoryNoSlash <- getRequest app "/assets" [htmlAccept]
        assertStatus HTTP.status404 directoryNoSlash
        existing <- getRequest app "/existing-dir" [htmlAccept]
        assertStatus HTTP.status404 existing
        assertBodyExcludes "HEDGER_SHELL" existing
        existingSlash <- getRequest app "/existing-dir/" [htmlAccept]
        assertStatus HTTP.status404 existingSlash
        assertBodyExcludes "HEDGER_SHELL" existingSlash
        missingManifest <- getRequest app "/missing.webmanifest" []
        assertStatus HTTP.status404 missingManifest

rejectsUnsafePaths :: IO ()
rejectsUnsafePaths =
    withFrontendApp True $ \_ app -> do
        forEachBadPath app "/assets/%2e%2e/index.html"
        forEachBadPath app "/assets/%252e%252e/index.html"
        forEachBadPath app "/assets/%252Findex.html"
        forEachBadPath app "/assets/%5c..%5cindex.html"
        forEachBadPath app "/assets/foo%00.js"
        forEachBadPath app "/%2Fetc%2Fpasswd"
        forEachBadPath app "/assets/../index.html"
        forEachBadPath app "/assets/..\\index.html"
        withWarpServer app $ \port -> do
            (status, _, _) <- rawExchange port "GET" "//etc/passwd" "hedger.test" []
            assertEqual "double-slash absolute path rejected" 400 status
            (upperStatus, _, upperBody) <-
                rawExchange port "GET" "/assets/%2E%2E/index.html" "hedger.test" []
            assertEqual "uppercase encoded traversal rejected" 400 upperStatus
            assertBodyFragment "Bad request." upperBody
            (nullStatus, _, _) <-
                rawExchange port "GET" "/assets/foo%00.js" "hedger.test" []
            assertEqual "raw encoded NUL rejected" 400 nullStatus
            (slashStatus, _, _) <-
                rawExchange port "GET" "/api%2Fhealth/live" "hedger.test" []
            assertBool "encoded API slash rejected" (slashStatus == 400 || slashStatus == 404)

forEachBadPath :: Application -> ByteString -> IO ()
forEachBadPath app path = do
    response <- getRequest app path [htmlAccept]
    assertStatus HTTP.status400 response
    assertContentType "text/plain; charset=utf-8" response
    assertBodyLiteral "Bad request.\n" response
    assertBodyExcludes "HEDGER_SHELL" response

rejectsSymlinkEscapes :: IO ()
rejectsSymlinkEscapes =
    withFrontendApp True $ \root app ->
        withTemporaryDirectory "hedger-secret-XXXXXX" $ \secretDir -> do
            let secretFile = secretDir </> "secret.txt"
            ByteString.writeFile secretFile "TOP-SECRET-CONTENT\n"
            Directory.createFileLink secretFile (root </> "escape")
            Directory.createFileLink secretFile (root </> "assets" </> "escape.js")
            Directory.createDirectoryLink secretDir (root </> "escape-dir")
            escaped <- getRequest app "/escape" [htmlAccept]
            assertStatus HTTP.status404 escaped
            assertBodyExcludes "TOP-SECRET-CONTENT" escaped
            assertBodyExcludes "HEDGER_SHELL" escaped
            escapedSlash <- getRequest app "/escape/" [htmlAccept]
            assertStatus HTTP.status404 escapedSlash
            assertBodyExcludes "HEDGER_SHELL" escapedSlash
            escapedAsset <- getRequest app "/assets/escape.js" [htmlAccept]
            assertStatus HTTP.status404 escapedAsset
            assertBodyExcludes "TOP-SECRET-CONTENT" escapedAsset
            escapedDir <- getRequest app "/escape-dir" [htmlAccept]
            assertStatus HTTP.status404 escapedDir
            assertBodyExcludes "HEDGER_SHELL" escapedDir
            escapedDirSlash <- getRequest app "/escape-dir/" [htmlAccept]
            assertStatus HTTP.status404 escapedDirSlash
            assertBodyExcludes "HEDGER_SHELL" escapedDirSlash
            escapedDirFile <- getRequest app "/escape-dir/secret.txt" [htmlAccept]
            assertStatus HTTP.status404 escapedDirFile
            assertBodyExcludes "TOP-SECRET-CONTENT" escapedDirFile

missingRootAndDotfiles :: IO ()
missingRootAndDotfiles = do
    withTemporaryDirectory "hedger-empty-root-XXXXXX" $ \parent -> do
        let missingRoot = parent </> "does-not-exist"
            app = catalogApplicationFor (Just (FrontendConfig (Text.pack missingRoot) False []))
        forEachMissingShell app "/"
        forEachMissingShell app "/index.html"
        forEachMissingShell app "/transactions"
        sw <- getRequest app "/sw.js" []
        assertStatus HTTP.status404 sw
        assertBodyExcludes "HEDGER_SHELL" sw
    withTemporaryDirectory "hedger-no-index-XXXXXX" $ \root -> do
        let app = catalogApplicationFor (Just (FrontendConfig (Text.pack root) True []))
        forEachMissingShell app "/"
        forEachMissingShell app "/index.html"
        forEachMissingShell app "/transactions"
    withFixtureRoot $ \root -> do
        let frontend = FrontendConfig (Text.pack root) True []
            app = catalogApplicationFor (Just frontend)
        dotfile <- getRequest app "/.env" [htmlAccept]
        assertStatus HTTP.status400 dotfile
        assertContentType "text/plain; charset=utf-8" dotfile
        dotAsset <- getRequest app "/assets/.hidden.js" []
        assertStatus HTTP.status400 dotAsset
        assertBodyExcludes "HEDGER_SHELL" dotAsset
        Directory.removeFile (root </> "index.html")
        withTemporaryDirectory "hedger-secret-index-XXXXXX" $ \secretDir -> do
            let secretIndex = secretDir </> "secret.html"
            ByteString.writeFile secretIndex "<html>TOP-SECRET-INDEX</html>\n"
            Directory.createFileLink secretIndex (root </> "index.html")
            rootResponse <- getRequest app "/" [htmlAccept]
            assertStatus HTTP.status404 rootResponse
            assertBodyExcludes "TOP-SECRET-INDEX" rootResponse
            indexResponse <- getRequest app "/index.html" [htmlAccept]
            assertStatus HTTP.status404 indexResponse
            assertBodyExcludes "TOP-SECRET-INDEX" indexResponse
            spaResponse <- getRequest app "/transactions" [htmlAccept]
            assertStatus HTTP.status404 spaResponse
            assertBodyExcludes "TOP-SECRET-INDEX" spaResponse

forEachMissingShell :: Application -> ByteString -> IO ()
forEachMissingShell app path = do
    response <- getRequest app path [htmlAccept]
    assertStatus HTTP.status404 response
    assertContentType "text/plain; charset=utf-8" response
    assertBodyLiteral "Not found.\n" response
    assertBodyExcludes "HEDGER_SHELL" response

serviceWorkerSelection :: IO ()
serviceWorkerSelection = do
    expectedSw <- readPublicFile "sw.js"
    expectedCleanup <- readPublicFile "sw-cleanup.js"
    expectedDisabledConfig <- readPublicFile "hedger-config.js"
    assertEqual
        "public fallback runtime config matches enabled output"
        runtimeConfigEnabled
        expectedDisabledConfig
    withFrontendApp True $ \root app -> do
        worker <- getRequest app "/sw.js" []
        assertStatus HTTP.status200 worker
        assertBodyLiteral expectedSw worker
        assertContentType "text/javascript" worker
        assertHeaderValue HTTP.hCacheControl "no-cache" worker
        assertHeaderValue "X-Hedger-App" "1" worker
        disabledConfig <- getRequest app "/hedger-config.js" []
        assertStatus HTTP.status200 disabledConfig
        assertBodyLiteral runtimeConfigEnabled disabledConfig
        assertContentType "text/javascript; charset=utf-8" disabledConfig
        assertHeaderValue HTTP.hCacheControl "no-cache" disabledConfig
        assertHeaderValue "X-Hedger-App" "1" disabledConfig
        assertBodyExcludes (TextEncoding.encodeUtf8 (Text.pack root)) disabledConfig
        let disabledApp =
                catalogApplicationFor
                    (Just (FrontendConfig (Text.pack root) False []))
        disabledRuntimeConfigResponse <- getRequest disabledApp "/hedger-config.js" []
        assertStatus HTTP.status200 disabledRuntimeConfigResponse
        assertBodyLiteral runtimeConfigDisabled disabledRuntimeConfigResponse
        assertContentType "text/javascript; charset=utf-8" disabledRuntimeConfigResponse
        assertHeaderValue HTTP.hCacheControl "no-cache" disabledRuntimeConfigResponse
        assertHeaderValue "X-Hedger-App" "1" disabledRuntimeConfigResponse
        cleanup <- getRequest disabledApp "/sw.js" []
        assertStatus HTTP.status200 cleanup
        assertBodyLiteral expectedCleanup cleanup
        assertContentType "text/javascript" cleanup
        assertHeaderValue HTTP.hCacheControl "no-cache" cleanup
        assertHeaderValue "X-Hedger-App" "1" cleanup
        cleanupBody <- pure (LazyByteString.toStrict cleanup.simpleBody)
        assertBodyFragment "startsWith(\"hedger-\")" cleanupBody
        assertBodyFragment "skipWaiting()" cleanupBody
        assertBodyFragment "clients.claim()" cleanupBody
        assertBodyFragment "registration.unregister()" cleanupBody
        normalSw <- getRequest app "/sw.js" []
        assertBodyFragment "scheduleCacheWrite" (LazyByteString.toStrict normalSw.simpleBody)

allowedHostsEnforcement :: IO ()
allowedHostsEnforcement =
    withFrontendApp True $ \root _ -> do
        let allowedApp =
                catalogApplicationFor
                    (Just (FrontendConfig (Text.pack root) True ["HedGER.Test", "[::1]"]))
            portAllowedApp =
                catalogApplicationFor
                    (Just (FrontendConfig (Text.pack root) True ["hedger.test:8443"]))
            permissiveApp =
                catalogApplicationFor
                    (Just (FrontendConfig (Text.pack root) True []))
        allowed <- getRequest allowedApp "/" [("Host", "hedger.test")]
        assertStatus HTTP.status200 allowed
        assertBodyContains "HEDGER_SHELL" allowed
        caseVariant <- getRequest allowedApp "/" [("Host", "HEDGER.TEST:1234")]
        assertStatus HTTP.status200 caseVariant
        apiAllowed <- getRequest allowedApp "/api/v1/health/live" [("Host", "hedger.test:8080")]
        assertStatus HTTP.status200 apiAllowed
        ipv6Allowed <- getRequest allowedApp "/" [("Host", "[::1]:8080")]
        assertStatus HTTP.status200 ipv6Allowed
        ipv6NoPort <- getRequest allowedApp "/" [("Host", "[::1]")]
        assertStatus HTTP.status200 ipv6NoPort
        deniedStatic <- getRequest allowedApp "/" [("Host", "evil.test")]
        assertStatus HTTP.status403 deniedStatic
        assertContentType "text/plain; charset=utf-8" deniedStatic
        assertBodyLiteral "Host is not allowed.\n" deniedStatic
        assertHeaderAbsent "X-Hedger-App" deniedStatic
        assertHeaderAbsent "Cache-Control" deniedStatic
        assertRequestIdHeader deniedStatic >> pure ()
        deniedStaticHead <-
            headRequest allowedApp "/" [("Host", "evil.test")]
        assertStatus HTTP.status403 deniedStaticHead
        assertBodyLiteral ByteString.empty deniedStaticHead
        deniedApi <-
            getRequest
                allowedApp
                "/api/v1/health/live"
                [("Host", "evil.test"), ("X-Request-ID", "host-test-id")]
        assertErrorEnvelope
            HTTP.status403
            "host_not_allowed"
            "The request host is not allowed."
            "host-test-id"
            deniedApi
        missingHost <- getRequest allowedApp "/" []
        assertStatus HTTP.status403 missingHost
        duplicateHostStatic <-
            getRequest
                allowedApp
                "/"
                [("Host", "hedger.test"), ("Host", "hedger.test")]
        assertStatus HTTP.status403 duplicateHostStatic
        duplicateHostApi <-
            getRequest
                allowedApp
                "/api/v1/health/live"
                [("Host", "hedger.test"), ("Host", "hedger.test")]
        _ <-
            assertGeneratedErrorEnvelope
                HTTP.status403
                "host_not_allowed"
                "The request host is not allowed."
                duplicateHostApi
        malformedHost <- getRequest allowedApp "/" [("Host", "hedger.test:abc")]
        assertStatus HTTP.status403 malformedHost
        malformedIpv6 <- getRequest allowedApp "/" [("Host", "::1")]
        assertStatus HTTP.status403 malformedIpv6
        malformedBracket <- getRequest allowedApp "/" [("Host", "[::1")]
        assertStatus HTTP.status403 malformedBracket
        outOfRangePort <- getRequest allowedApp "/" [("Host", "hedger.test:65536")]
        assertStatus HTTP.status403 outOfRangePort
        nonAsciiHost <- getRequest allowedApp "/" [("Host", "hedger.test:１２３")]
        assertStatus HTTP.status403 nonAsciiHost
        allowedPort <- getRequest portAllowedApp "/" [("Host", "hedger.test:8443")]
        assertStatus HTTP.status200 allowedPort
        mismatchPort <- getRequest portAllowedApp "/" [("Host", "hedger.test:8080")]
        assertStatus HTTP.status403 mismatchPort
        missingPort <- getRequest portAllowedApp "/" [("Host", "hedger.test")]
        assertStatus HTTP.status403 missingPort
        permissive <- getRequest permissiveApp "/" [("Host", "anything.test")]
        assertStatus HTTP.status200 permissive
        permissiveApi <- getRequest permissiveApp "/api/v1/health/live" [("Host", "anything.test")]
        assertStatus HTTP.status200 permissiveApi
        permissiveMalformed <- getRequest permissiveApp "/" [("Host", "host:abc")]
        assertStatus HTTP.status200 permissiveMalformed

requestIdsEverywhere :: IO ()
requestIdsEverywhere =
    withFrontendApp True $ \_ app -> do
        let suppliedText = "client-request._:123" :: Text.Text
            supplied = TextEncoding.encodeUtf8 suppliedText
            headers extra = ("X-Request-ID", supplied) : extra
        api <- getRequest app "/api/v1/health/live" (headers [("Host", "hedger.test")])
        assertHeaderValue "X-Request-ID" supplied api
        unknown <- getRequest app "/api/unknown" (headers [])
        assertErrorEnvelope
            HTTP.status404
            "not_found"
            "The API route was not found."
            suppliedText
            unknown
        asset <- getRequest app "/assets/index-oAQmsrTD.js" (headers [])
        assertHeaderValue "X-Request-ID" supplied asset
        index <- getRequest app "/index.html" (headers [])
        assertHeaderValue "X-Request-ID" supplied index
        spa <- getRequest app "/transactions" (headers [htmlAccept])
        assertHeaderValue "X-Request-ID" supplied spa
        missing <- getRequest app "/missing" (headers [])
        assertHeaderValue "X-Request-ID" supplied missing
        generatedFirst <- getRequest app "/assets/index-oAQmsrTD.js" []
        firstId <- assertRequestIdHeader generatedFirst
        assertUuid firstId
        generatedSecond <- getRequest app "/assets/index-oAQmsrTD.js" []
        secondId <- assertRequestIdHeader generatedSecond
        assertUuid secondId
        assertBool "generated request IDs are unique" (firstId /= secondId)
        forEachGeneratedId app [("X-Request-ID", "")]
        forEachGeneratedId app [("X-Request-ID", "line\nbreak")]
        forEachGeneratedId app [("X-Request-ID", "has space")]
        forEachGeneratedId app [("X-Request-ID", ByteString.replicate 129 97)]
        forEachGeneratedId app [("X-Request-ID", ByteString.pack [0x58, 0xff])]
        forEachGeneratedId
            app
            [("X-Request-ID", "first-id"), ("X-Request-ID", "second-id")]

forEachGeneratedId :: Application -> [(HTTP.HeaderName, ByteString)] -> IO ()
forEachGeneratedId app headers = do
    response <- getRequest app "/assets/index-oAQmsrTD.js" headers
    requestIds <- pure (responseHeadersNamed "X-Request-ID" response)
    assertEqual "single response request ID" 1 (length requestIds)
    case requestIds of
        [rawId] -> assertUuid rawId
        _ -> assertFailure "missing generated request ID"

preservesHttpSemantics :: IO ()
preservesHttpSemantics =
    withFrontendApp True $ \_ app ->
        withWarpServer app $ \port -> do
            (status, headers, body) <-
                rawExchange
                    port
                    "GET"
                    "/assets/index-oAQmsrTD.js"
                    "hedger.test"
                    [("Accept-Encoding", "gzip, br")]
            assertEqual "GET asset status" 200 status
            assertEqual "GET asset body" assetJs body
            assertEqual "GET asset type" (Just "text/javascript") (rawHeader "Content-Type" headers)
            assertEqual
                "GET asset cache"
                (Just "public, max-age=31536000, immutable")
                (rawHeader "Cache-Control" headers)
            assertEqual "GET asset app header" (Just "1") (rawHeader "X-Hedger-App" headers)
            assertRawHeaderAbsent "Content-Encoding" headers
            assertEqual
                "GET asset length"
                (Just (ByteString8.pack (show (ByteString.length assetJs))))
                (rawHeader "Content-Length" headers)
            etag <- requireRawHeader "ETag" headers
            assertValidEtag etag
            lastModified <- requireRawHeader "Last-Modified" headers
            (notModifiedStatus, notModifiedHeaders, notModifiedBody) <-
                rawExchange
                    port
                    "GET"
                    "/assets/index-oAQmsrTD.js"
                    "hedger.test"
                    [("If-None-Match", etag)]
            assertEqual "conditional status" 304 notModifiedStatus
            assertEqual "conditional body" ByteString.empty notModifiedBody
            assertRawHeaderAbsent "Content-Type" notModifiedHeaders
            assertRawHeader "ETag" etag notModifiedHeaders
            assertRawHeader "Last-Modified" lastModified notModifiedHeaders
            assertRawHeader
                "Cache-Control"
                "public, max-age=31536000, immutable"
                notModifiedHeaders
            assertRawHeader "X-Hedger-App" "1" notModifiedHeaders
            assertRawHeaderAbsent "Content-Length" notModifiedHeaders
            assertRawHeaderPresent "X-Request-ID" notModifiedHeaders
            weakStatus <-
                rawStatus
                    port
                    "GET"
                    "/assets/index-oAQmsrTD.js"
                    "hedger.test"
                    [("If-None-Match", "W/" <> etag)]
            assertEqual "weak ETag matches" 304 weakStatus
            nonMatchingStatus <-
                rawStatus
                    port
                    "GET"
                    "/assets/index-oAQmsrTD.js"
                    "hedger.test"
                    [("If-None-Match", "\"not-matching\"")]
            assertEqual "non-matching If-None-Match serves 200" 200 nonMatchingStatus
            imsStatus <-
                rawStatus
                    port
                    "GET"
                    "/assets/index-oAQmsrTD.js"
                    "hedger.test"
                    [("If-Modified-Since", lastModified)]
            assertEqual "If-Modified-Since not modified" 304 imsStatus
            oldImsStatus <-
                rawStatus
                    port
                    "GET"
                    "/assets/index-oAQmsrTD.js"
                    "hedger.test"
                    [("If-Modified-Since", "Thu, 01 Jan 1970 00:00:00 GMT")]
            assertEqual "old If-Modified-Since serves 200" 200 oldImsStatus
            precedenceStatus <-
                rawStatus
                    port
                    "GET"
                    "/assets/index-oAQmsrTD.js"
                    "hedger.test"
                    [ ("If-None-Match", "\"not-matching\"")
                    , ("If-Modified-Since", lastModified)
                    ]
            assertEqual "non-matching If-None-Match takes precedence" 200 precedenceStatus
            (rangeStatus, rangeHeaders, rangeBody) <-
                rawExchange
                    port
                    "GET"
                    "/assets/index-oAQmsrTD.js"
                    "hedger.test"
                    [("Range", "bytes=0-4")]
            assertEqual "range status" 206 rangeStatus
            assertEqual "range body" "conso" rangeBody
            assertRawHeader
                "Content-Range"
                ("bytes 0-4/" <> ByteString8.pack (show (ByteString.length assetJs)))
                rangeHeaders
            assertRawHeader "Content-Length" "5" rangeHeaders
            assertRawHeader "ETag" etag rangeHeaders
            assertRawHeader "Last-Modified" lastModified rangeHeaders
            assertRawHeader
                "Cache-Control"
                "public, max-age=31536000, immutable"
                rangeHeaders
            assertRawHeader "X-Hedger-App" "1" rangeHeaders
            assertRawHeader "Content-Type" "text/javascript" rangeHeaders
            assertRawHeaderPresent "X-Request-ID" rangeHeaders
            (unsatisfiableStatus, unsatisfiableHeaders, unsatisfiableBody) <-
                rawExchange
                    port
                    "GET"
                    "/assets/index-oAQmsrTD.js"
                    "hedger.test"
                    [("Range", "bytes=9999-")]
            assertEqual "unsatisfiable range status" 416 unsatisfiableStatus
            assertEqual "unsatisfiable body" ByteString.empty unsatisfiableBody
            assertRawHeader
                "Content-Range"
                ("bytes */" <> ByteString8.pack (show (ByteString.length assetJs)))
                unsatisfiableHeaders
            assertRawHeader "Content-Length" "0" unsatisfiableHeaders
            assertRawHeader
                "Cache-Control"
                "public, max-age=31536000, immutable"
                unsatisfiableHeaders
            assertRawHeader "X-Hedger-App" "1" unsatisfiableHeaders
            assertRawHeader "ETag" etag unsatisfiableHeaders
            assertRawHeader "Last-Modified" lastModified unsatisfiableHeaders
            assertRawHeaderPresent "X-Request-ID" unsatisfiableHeaders

rangeAndIfRangeEdgeCases :: IO ()
rangeAndIfRangeEdgeCases =
    withFrontendApp True $ \_ app ->
        withWarpServer app $ \port -> do
            (_, baseHeaders, _) <-
                rawExchange port "GET" "/assets/index-oAQmsrTD.js" "hedger.test" []
            etag <- requireRawHeader "ETag" baseHeaders
            lastModified <- requireRawHeader "Last-Modified" baseHeaders
            mapM_
                (assertRangeIgnored port)
                [ "bytes=0-1,4-5"
                , "bytes=0-1,9999-10000"
                , "bytes=9999-10000,20000-30000"
                , "bytes=abc"
                , "bytes=5-2"
                , "units=0-1"
                , "bytes=0-1,"
                , "bytes=-0"
                ]
            assertPartialRange port "bytes=0-4" [("If-Range", etag)] "conso"
            assertPartialRange port "bytes=0-4" [("If-Range", lastModified)] "conso"
            mapM_
                ( \ifRange ->
                    assertRangeIgnoredHeaders
                        port
                        [("Range", "bytes=0-4"), ("If-Range", ifRange)]
                )
                [ "\"not-matching\""
                , "W/" <> etag
                , "Thu, 01 Jan 1970 00:00:00 GMT"
                , "not-a-date"
                ]
            -- If-Range mismatch also ignores an otherwise unsatisfiable range.
            (fullStatus, fullHeaders, fullBody) <-
                rawExchange
                    port
                    "GET"
                    "/assets/index-oAQmsrTD.js"
                    "hedger.test"
                    [ ("Range", "bytes=9999-")
                    , ("If-Range", "\"not-matching\"")
                    ]
            assertEqual "If-Range mismatch ignores bad range" 200 fullStatus
            assertEqual "If-Range mismatch full body" assetJs fullBody
            assertRawHeaderAbsent "Content-Range" fullHeaders

assertRangeIgnored :: Int -> ByteString -> IO ()
assertRangeIgnored port rangeValue =
    assertRangeIgnoredHeaders port [("Range", rangeValue)]

assertRangeIgnoredHeaders :: Int -> [(ByteString, ByteString)] -> IO ()
assertRangeIgnoredHeaders port extraHeaders = do
    (status, headers, body) <-
        rawExchange port "GET" "/assets/index-oAQmsrTD.js" "hedger.test" extraHeaders
    let label = "ignored range " <> show extraHeaders
    assertEqual (label <> " returns 200") 200 status
    assertEqual (label <> " returns full body") assetJs body
    assertRawHeaderAbsent "Content-Range" headers
    assertRawHeader
        "Content-Length"
        (ByteString8.pack (show (ByteString.length assetJs)))
        headers

assertPartialRange :: Int -> ByteString -> [(ByteString, ByteString)] -> ByteString -> IO ()
assertPartialRange port rangeValue extraHeaders expectedBody = do
    (status, headers, body) <-
        rawExchange
            port
            "GET"
            "/assets/index-oAQmsrTD.js"
            "hedger.test"
            (("Range", rangeValue) : extraHeaders)
    assertEqual "honored range status" 206 status
    assertEqual "honored range body" expectedBody body
    assertRawHeaderPresent "Content-Range" headers
    assertRawHeaderPresent "ETag" headers
    assertRawHeaderPresent "Last-Modified" headers

data ExpectedHead
    = ExpectedHead
        Int
        (Maybe ByteString)
        (Maybe ByteString)
        Bool
        Bool
        (Maybe ByteString)

assertHeadResponse ::
    Int ->
    ByteString ->
    [(ByteString, ByteString)] ->
    ExpectedHead ->
    IO ()
assertHeadResponse port path extraHeaders expectation = do
    let ExpectedHead status contentType cacheControl appHeader validators expectedLength =
            expectation
    (actualStatus, headers, body) <-
        rawExchange port "HEAD" path "hedger.test" extraHeaders
    assertEqual ("HEAD status " <> show path) status actualStatus
    assertEqual ("HEAD body " <> show path) ByteString.empty body
    assertEqual ("HEAD type " <> show path) contentType (rawHeader "Content-Type" headers)
    assertEqual ("HEAD cache " <> show path) cacheControl (rawHeader "Cache-Control" headers)
    if appHeader
        then assertRawHeader "X-Hedger-App" "1" headers
        else assertRawHeaderAbsent "X-Hedger-App" headers
    if validators
        then do
            etag <- requireRawHeader "ETag" headers
            assertValidEtag etag
            requireRawHeader "Last-Modified" headers >> pure ()
        else do
            assertRawHeaderAbsent "ETag" headers
            assertRawHeaderAbsent "Last-Modified" headers
    assertEqual ("HEAD length " <> show path) expectedLength (rawHeader "Content-Length" headers)
    assertRawHeaderPresent "X-Request-ID" headers

headCoverage :: IO ()
headCoverage = do
    expectedSw <- readPublicFile "sw.js"
    expectedCleanup <- readPublicFile "sw-cleanup.js"
    withFrontendApp True $ \root app -> do
        let disabledApp =
                catalogApplicationFor
                    (Just (FrontendConfig (Text.pack root) False []))
            indexLength = ByteString8.pack (show (ByteString.length indexHtml))
            indexHead =
                ExpectedHead
                    200
                    (Just "text/html")
                    (Just "no-cache")
                    True
                    True
                    (Just indexLength)
            jsLength body = ByteString8.pack (show (ByteString.length body))
        withWarpServer app $ \port -> do
            assertHeadResponse port "/" [] indexHead
            assertHeadResponse
                port
                "/assets/index-oAQmsrTD.js"
                []
                ( ExpectedHead
                    200
                    (Just "text/javascript")
                    (Just "public, max-age=31536000, immutable")
                    True
                    True
                    (Just (jsLength assetJs))
                )
            assertHeadResponse
                port
                "/assets/plain-file.js"
                []
                ( ExpectedHead
                    200
                    (Just "text/javascript")
                    (Just "no-cache")
                    True
                    True
                    (Just (jsLength plainFileJs))
                )
            assertHeadResponse
                port
                "/transactions"
                [("Accept", "text/html")]
                indexHead
            assertHeadResponse
                port
                "/hedger-config.js"
                []
                ( ExpectedHead
                    200
                    (Just "text/javascript; charset=utf-8")
                    (Just "no-cache")
                    True
                    False
                    (Just (jsLength runtimeConfigEnabled))
                )
            assertHeadResponse
                port
                "/sw.js"
                []
                ( ExpectedHead
                    200
                    (Just "text/javascript")
                    (Just "no-cache")
                    True
                    True
                    (Just (jsLength expectedSw))
                )
            assertHeadResponse
                port
                "/assets/missing.js"
                []
                ( ExpectedHead
                    404
                    (Just "text/plain; charset=utf-8")
                    Nothing
                    False
                    False
                    Nothing
                )
        withWarpServer disabledApp $ \port ->
            assertHeadResponse
                port
                "/sw.js"
                []
                ( ExpectedHead
                    200
                    (Just "text/javascript")
                    (Just "no-cache")
                    True
                    True
                    (Just (jsLength expectedCleanup))
                )

cleanupWorkerSymlinkMime :: IO ()
cleanupWorkerSymlinkMime =
    withTemporaryDirectory "hedger-cleanup-symlink-XXXXXX" $ \root -> do
        let target = root </> "worker-source.txt"
            workerBody = "self.addEventListener('activate', () => {});\n"
        ByteString.writeFile target workerBody
        Directory.createFileLink target (root </> "sw-cleanup.js")
        let app =
                catalogApplicationFor
                    (Just (FrontendConfig (Text.pack root) False []))
        response <- getRequest app "/sw.js" []
        assertStatus HTTP.status200 response
        assertHeaderValue HTTP.hContentType "text/javascript" response
        assertHeaderValue HTTP.hCacheControl "no-cache" response
        assertHeaderValue "X-Hedger-App" "1" response
        assertBodyLiteral workerBody response

assertRawHeader :: ByteString -> ByteString -> [(ByteString, ByteString)] -> IO ()
assertRawHeader name expected headers =
    assertEqual
        ("header " <> show name)
        (Just expected)
        (rawHeader name headers)

assertRawHeaderAbsent :: ByteString -> [(ByteString, ByteString)] -> IO ()
assertRawHeaderAbsent name headers =
    assertEqual
        ("absent header " <> show name)
        Nothing
        (rawHeader name headers)

assertRawHeaderPresent :: ByteString -> [(ByteString, ByteString)] -> IO ()
assertRawHeaderPresent name headers =
    assertBool
        ("present header " <> show name)
        (rawHeader name headers /= Nothing)

requireRawHeader :: ByteString -> [(ByteString, ByteString)] -> IO ByteString
requireRawHeader name headers =
    case rawHeader name headers of
        Just value -> pure value
        Nothing -> assertFailure ("missing raw header " <> show name) >> fail "missing header"

rawStatus ::
    Int ->
    ByteString ->
    ByteString ->
    ByteString ->
    [(ByteString, ByteString)] ->
    IO Int
rawStatus port method path host headers = do
    (status, _, _) <- rawExchange port method path host headers
    pure status

sseCatalogApplication :: SnapshotStore -> Application
sseCatalogApplication store =
    let ledgerId = either (error . Text.unpack) id (mkLedgerId "personal")
        ledger = LedgerConfig "Personal" configuration
        catalog =
            Catalog
                { defaultLedger = Just ledgerId
                , ledgers = Map.fromList [(ledgerId, ledger)]
                , ledgerOrder = [ledgerId]
                , listenAddress = "127.0.0.1"
                , listenPort = testPort
                , frontend = Nothing
                }
     in makeCatalogApplication catalog (Map.fromList [(ledgerId, (ledger, store))])

sseStreamsUncompressed :: IO ()
sseStreamsUncompressed =
    withTemporaryJournal $ \journalPath -> do
        initialJournal <- ByteString.readFile "test/fixtures/shared.journal"
        ByteString.writeFile (Text.unpack journalPath) initialJournal
        store <- newSnapshotStore journalPath
        loaded <- reloadSnapshot store
        assertBool "initial journal loads" (either (const False) (const True) loaded)
        withWarpServer (sseCatalogApplication store) $ \port ->
            withSseConnection
                port
                [("X-Request-ID", "sse-request-id")]
                $ \(reader, status, headers) -> do
                    assertEqual "SSE status" 200 status
                    assertSseHeaders headers "sse-request-id"
                    firstEvent <- nextSseEvent reader
                    assertNoEventData firstEvent
                    assertBool "first event framing" ("\n\n" `ByteString.isSuffixOf` firstEvent)
                    let update =
                            "\n2024-04-30 Test SSE Update\n"
                                <> "    expenses:food  1 INR\n"
                                <> "    assets:cash:checking\n"
                    ByteString.writeFile (Text.unpack journalPath) (initialJournal <> update)
                    reloaded <- reloadSnapshot store
                    assertBool "updated journal loads" (either (const False) (const True) reloaded)
                    secondEvent <- nextSseEvent reader
                    assertBodyFragment "event:revision" secondEvent
                    assertBodyFragment "data:" secondEvent
                    assertBool "second event framing" ("\n\n" `ByteString.isSuffixOf` secondEvent)
                    assertBool "second event is incremental" (secondEvent /= firstEvent)

sseLastEventIdBehavior :: IO ()
sseLastEventIdBehavior = do
    store <- loadedStore
    withWarpServer (sseCatalogApplication store) $ \port -> do
        firstEvent <-
            withSseConnection
                port
                [("X-Request-ID", "sse-initial")]
                $ \(reader, status, headers) -> do
                    assertEqual "initial SSE status" 200 status
                    assertSseHeaders headers "sse-initial"
                    event <- nextSseEvent reader
                    assertNoEventData event
                    pure event
        currentId <-
            case eventIdValue firstEvent of
                Just value -> pure value
                Nothing -> assertFailure "missing SSE event id" >> fail "missing id"
        let onlyIdHeaderList requestId extra =
                ("X-Request-ID", requestId) : extra
        mapM_
            ( \(requestId, lastEventIdHeader) ->
                withSseConnection
                    port
                    (onlyIdHeaderList requestId [("Last-Event-ID", lastEventIdHeader)])
                    $ \(reader, status, headers) -> do
                        assertEqual "Last-Event-ID SSE status" 200 status
                        assertSseHeaders headers requestId
                        event <- nextSseEvent reader
                        assertNoEventData event
                        assertEqual "absent/equal ID returns initial id event" firstEvent event
            )
            [ ("sse-equal", currentId)
            , ("sse-invalid", "not-a-state")
            , ("sse-non-utf8", ByteString.pack [0xff, 0xfe])
            , ("sse-empty-revision", "revision:")
            , ("sse-empty-stale", "stale:")
            , ("sse-inner-space", "revision:stale old")
            , ("sse-inner-tab", "revision:stale\told")
            , ("sse-space-revision", "revision: stale")
            , ("sse-space-unavailable", "unavailable extra")
            , ("sse-case-revision", "REVISION:stale")
            , ("sse-case-stale", "Stale:stale")
            , ("sse-case-unavailable", "Unavailable")
            ]
        withSseConnection
            port
            [ ("X-Request-ID", "sse-stale")
            , ("Last-Event-ID", "revision:stale-old")
            ]
            $ \(reader, status, headers) -> do
                assertEqual "stale Last-Event-ID status" 200 status
                assertSseHeaders headers "sse-stale"
                event <- nextSseEvent reader
                expectedRevision <-
                    case ByteString8.stripPrefix "revision:" currentId of
                        Just revision -> pure revision
                        Nothing -> assertFailure "initial event id lacks revision prefix"
                assertEqual "stale event id" (Just currentId) (eventIdValue event)
                assertEqual "stale event name" (Just "revision") (eventFieldValue "event:" event)
                assertEqual
                    "stale event data"
                    (Just expectedRevision)
                    (eventFieldValue "data:" event)
                assertBool "stale event framing" ("\n\n" `ByteString.isSuffixOf` event)
                assertBool "stale event differs from id-only event" (event /= firstEvent)

assertNoEventData :: ByteString -> IO ()
assertNoEventData event = do
    assertBodyFragment "id:" event
    assertBool "no event-data field" (not ("data:" `ByteString.isInfixOf` event))
    assertBool "no event name" (not ("event:" `ByteString.isInfixOf` event))

eventIdValue :: ByteString -> Maybe ByteString
eventIdValue = eventFieldValue "id:"

eventFieldValue :: ByteString -> ByteString -> Maybe ByteString
eventFieldValue fieldName event =
    case [ line
         | line <- ByteString8.lines event
         , fieldName `ByteString.isPrefixOf` line
         ] of
        line : _ -> Just (trimRaw (ByteString.drop (ByteString.length fieldName) line))
        [] -> Nothing

assertSseHeaders :: [(ByteString, ByteString)] -> ByteString -> IO ()
assertSseHeaders headers expectedRequestId = do
    assertRawHeader "Transfer-Encoding" "chunked" headers
    assertRawHeaderAbsent "Content-Length" headers
    assertRawHeader "Content-Type" "text/event-stream" headers
    assertRawHeader "Cache-Control" "no-cache" headers
    assertRawHeader "X-Accel-Buffering" "no" headers
    assertRawHeaderAbsent "Content-Encoding" headers
    assertRawHeader "X-Request-ID" expectedRequestId headers

data SseReader = SseReader Socket (IORef ByteString) (IORef ByteString)

withSseConnection ::
    Int ->
    [(ByteString, ByteString)] ->
    ((SseReader, Int, [(ByteString, ByteString)]) -> IO a) ->
    IO a
withSseConnection port headers action =
    bracket
        (startSseConnection port headers)
        (\(reader, _, _) -> Socket.close (sseSocket reader))
        action

sseSocket :: SseReader -> Socket
sseSocket (SseReader client _ _) = client

startSseConnection ::
    Int ->
    [(ByteString, ByteString)] ->
    IO (SseReader, Int, [(ByteString, ByteString)])
startSseConnection port extraHeaders = do
    client <- connectSocket port
    SocketByteString.sendAll
        client
        ( "GET /api/v1/ledgers/personal/events HTTP/1.1\r\n"
            <> "Host: hedger.test\r\n"
            <> "Accept: text/event-stream\r\n"
            <> "Accept-Encoding: gzip, deflate, br\r\n"
            <> ByteString.concat
                [ name <> ": " <> value <> "\r\n"
                | (name, value) <- extraHeaders
                ]
            <> "\r\n"
        )
    result <- timeout 2000000 (readSseHeaders client ByteString.empty)
    case result of
        Nothing -> do
            Socket.close client
            assertFailure "timed out waiting for SSE headers" >> fail "timeout"
        Just (headPart, leftoverBody) -> do
            rawRef <- newIORef leftoverBody
            decodedRef <- newIORef ByteString.empty
            pure
                ( SseReader client rawRef decodedRef
                , parseRawStatus headPart
                , parseRawHeaders headPart
                )

readSseHeaders :: Socket -> ByteString -> IO (ByteString, ByteString)
readSseHeaders client accumulated = do
    chunk <- SocketByteString.recv client 4096
    if ByteString.null chunk
        then assertFailure "SSE connection closed before headers" >> fail "closed"
        else do
            let combined = accumulated <> chunk
                (headPart, remainder) = ByteString.breakSubstring "\r\n\r\n" combined
            if ByteString.null remainder
                then readSseHeaders client combined
                else pure (headPart, ByteString.drop 4 remainder)

nextSseEvent :: SseReader -> IO ByteString
nextSseEvent reader@(SseReader client rawRef decodedRef) = do
    decoded <- readIORef decodedRef
    case extractSseEvent decoded of
        Just (event, remainder) -> do
            writeIORef decodedRef remainder
            pure event
        Nothing -> do
            raw <- readIORef rawRef
            let (decodedChunk, leftoverRaw) = decodeChunkedRaw raw
            writeIORef rawRef leftoverRaw
            if not (ByteString.null decodedChunk)
                then do
                    modifyIORef' decodedRef (<> decodedChunk)
                    nextSseEvent reader
                else do
                    result <- timeout 2000000 (SocketByteString.recv client 4096)
                    case result of
                        Nothing ->
                            assertFailure "timed out waiting for SSE event" >> fail "timeout"
                        Just chunk
                            | ByteString.null chunk ->
                                assertFailure "SSE stream closed unexpectedly" >> fail "closed"
                            | otherwise -> do
                                writeIORef rawRef (leftoverRaw <> chunk)
                                nextSseEvent reader

extractSseEvent :: ByteString -> Maybe (ByteString, ByteString)
extractSseEvent decoded =
    case ByteString.breakSubstring "\n\n" decoded of
        (before, after)
            | not (ByteString.null after) ->
                Just (before <> "\n\n", ByteString.drop 2 after)
            | otherwise ->
                case ByteString.breakSubstring "\r\n\r\n" decoded of
                    (beforeCrlf, afterCrlf)
                        | not (ByteString.null afterCrlf) ->
                            Just (beforeCrlf <> "\r\n\r\n", ByteString.drop 4 afterCrlf)
                        | otherwise -> Nothing

decodeChunkedRaw :: ByteString -> (ByteString, ByteString)
decodeChunkedRaw raw =
    case ByteString.breakSubstring "\r\n" raw of
        (sizeLine, rest)
            | ByteString.null rest -> (ByteString.empty, raw)
            | otherwise ->
                case parseChunkSize sizeLine of
                    Nothing -> (ByteString.empty, raw)
                    Just 0 -> (ByteString.empty, ByteString.drop 2 rest)
                    Just size ->
                        let afterSize = ByteString.drop 2 rest
                         in if ByteString.length afterSize < size + 2
                                then (ByteString.empty, raw)
                                else
                                    let (payload, tailPart) = ByteString.splitAt size afterSize
                                     in if not ("\r\n" `ByteString.isPrefixOf` tailPart)
                                            then (ByteString.empty, raw)
                                            else
                                                let (more, leftover) =
                                                        decodeChunkedRaw
                                                            (ByteString.drop 2 tailPart)
                                                 in (payload <> more, leftover)

parseChunkSize :: ByteString -> Maybe Int
parseChunkSize raw
    | ByteString.null raw = Nothing
    | ByteString.length raw > 16 = Nothing
    | not (ByteString.all isHexByte raw) = Nothing
    | otherwise =
        Just
            ( ByteString.foldl'
                (\accumulator byte -> accumulator * 16 + hexValue byte)
                0
                raw
            )
  where
    isHexByte byte =
        (byte >= 48 && byte <= 57)
            || (byte >= 97 && byte <= 102)
            || (byte >= 65 && byte <= 70)
    hexValue byte
        | byte >= 48 && byte <= 57 = fromIntegral (byte - 48)
        | byte >= 97 && byte <= 102 = fromIntegral (byte - 87)
        | otherwise = fromIntegral (byte - 55)

trimRaw :: ByteString -> ByteString
trimRaw raw =
    let strippedFront =
            ByteString.dropWhile (\byte -> byte == 32 || byte == 9) raw
     in ByteString.reverse
            ( ByteString.dropWhile
                (\byte -> byte == 32 || byte == 9)
                (ByteString.reverse strippedFront)
            )

withWarpServer :: Application -> (Int -> IO a) -> IO a
withWarpServer app action = testWithApplication (pure app) action

rawExchange ::
    Int ->
    ByteString ->
    ByteString ->
    ByteString ->
    [(ByteString, ByteString)] ->
    IO (Int, [(ByteString, ByteString)], ByteString)
rawExchange port method path host extraHeaders =
    bracket (connectSocket port) Socket.close $ \client -> do
        SocketByteString.sendAll client (rawRequest method path host extraHeaders)
        result <- timeout 2000000 (readUntilClose client)
        raw <-
            maybe
                (assertFailure "timed out waiting for HTTP response" >> fail "timeout")
                pure
                result
        pure (parseRawResponse raw)

connectSocket :: Int -> IO Socket
connectSocket port = do
    client <- Socket.socket AF_INET Stream Socket.defaultProtocol
    Socket.connect
        client
        (SockAddrInet (fromIntegral port) (Socket.tupleToHostAddress (127, 0, 0, 1)))
    pure client

readUntilClose :: Socket -> IO ByteString
readUntilClose client = do
    chunk <- SocketByteString.recv client 32768
    if ByteString.null chunk
        then pure ByteString.empty
        else (chunk <>) <$> readUntilClose client

rawRequest ::
    ByteString ->
    ByteString ->
    ByteString ->
    [(ByteString, ByteString)] ->
    ByteString
rawRequest method path host extraHeaders =
    method
        <> " "
        <> path
        <> " HTTP/1.1\r\nHost: "
        <> host
        <> "\r\nConnection: close\r\n"
        <> ByteString.concat
            [ name <> ": " <> value <> "\r\n"
            | (name, value) <- extraHeaders
            ]
        <> "\r\n"

parseRawResponse :: ByteString -> (Int, [(ByteString, ByteString)], ByteString)
parseRawResponse raw =
    let (headPart, remainder) = ByteString.breakSubstring "\r\n\r\n" raw
        body = ByteString.drop 4 remainder
     in (parseRawStatus headPart, parseRawHeaders headPart, body)

parseRawStatus :: ByteString -> Int
parseRawStatus headPart =
    case ByteString8.lines headPart of
        statusLine : _ ->
            case ByteString8.words (clearCr statusLine) of
                _ : code : _ -> maybe 0 id (readMaybe (ByteString8.unpack code))
                _ -> 0
        [] -> 0

parseRawHeaders :: ByteString -> [(ByteString, ByteString)]
parseRawHeaders headPart =
    case ByteString8.lines headPart of
        _statusLine : headerLines ->
            fmap parseHeaderLine (filter (not . ByteString.null) headerLines)
        [] -> []

parseHeaderLine :: ByteString -> (ByteString, ByteString)
parseHeaderLine line =
    let cleaned = clearCr line
        (name, remainder) = ByteString.breakSubstring ":" cleaned
        value = ByteString.dropWhile (== 32) (ByteString.drop 1 remainder)
     in (ByteString8.map Char.toLower name, value)

rawHeader :: ByteString -> [(ByteString, ByteString)] -> Maybe ByteString
rawHeader name headers =
    lookup (ByteString8.map Char.toLower name) headers

clearCr :: ByteString -> ByteString
clearCr = ByteString8.filter (/= '\r')
