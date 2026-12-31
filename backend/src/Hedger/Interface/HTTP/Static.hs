{- | Static frontend serving for the composed Hedger server.

The backend serves the built frontend alongside the API. Every request reaches
this module only after the API ownership check, so @/api@ and @/api/*@ keep the
API error envelope. Static responses never use the API error envelope.

Response rules:

* Only @GET@ and @HEAD@ are accepted; other methods receive @405@ with
  @Allow: GET, HEAD@.
* Malformed or unsafe paths (traversal, encoded separators, backslashes, NUL,
  absolute segments, dotfiles, or paths escaping the configured root through
  symlinks) are rejected with @400@ or @404@ and never fall back to the
  application shell.
* Existing directories, including symlinked directories inside or escaping the
  root, return @404@; directory listings are never produced.
* SPA fallback to @index.html@ happens only for @GET@/@HEAD@ requests that
  explicitly accept HTML (@text/html@ or @application/xhtml+xml@ with a
  non-zero @q@) on a non-API, non-asset path that does not resolve to an
  existing entry. Wildcard-only @Accept: */*@ does not trigger fallback.
* Only @/assets/<name>-<hash>.<ext>@ with a single alphanumeric final extension
  (excluding @.map@), a non-empty name, and a final hyphen followed by exactly
  eight ASCII letters, digits, underscores, or hyphens receives
  @Cache-Control: public, max-age=31536000, immutable@. Everything else,
  including @index.html@, @/@, @/sw.js@, @/hedger-config.js@, manifests, icons,
  unhashed assets, and source maps, receives @Cache-Control: no-cache@.
* Successful frontend responses carry @X-Hedger-App: 1@.
* Conditional requests use ETag/If-None-Match and Last-Modified/
  If-Modified-Since; range requests are handled by Warp over @responseFile@.
* The backend installs no compression middleware. Static assets and API SSE
  streams are sent uncompressed and unbuffered; edge proxies may compress
  static assets but must not buffer or compress @/api/*@ event streams.
-}
module Hedger.Interface.HTTP.Static (
    runtimeConfigSource,
    staticApplication,
) where

import Control.Exception (IOException, try)
import Crypto.Hash.MD5 qualified as MD5
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString8
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Char qualified as Char
import Data.List qualified as List
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TextEncoding
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Network.Wai.Application.Static (defaultWebAppSettings, staticApp)
import Network.Wai.Internal qualified as WaiInternal
import System.Directory qualified as Directory
import System.FilePath (addTrailingPathSeparator, makeRelative, splitDirectories, (</>))
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.Posix.Files qualified as PosixFiles

import Hedger.Config (FrontendConfig (..))

staticApplication :: FrontendConfig -> Wai.Application
staticApplication frontend request respond
    | request.requestMethod /= HTTP.methodGet
        && request.requestMethod /= HTTP.methodHead =
        respond methodNotAllowedResponse
    | otherwise =
        case classifyPath request of
            Left () -> respond (plainResponse HTTP.status400 "Bad request.\n" request)
            Right StaticRoot -> serveIndex frontend request respond
            Right (StaticDirectory segments)
                | isAssetPath segments -> respond (notFoundResponse request)
                | otherwise -> resolveDirectoryOrFallback frontend request segments respond
            Right (StaticFile segments)
                | segments == ["hedger-config.js"] ->
                    respond (runtimeConfigResponse frontend request)
                | segments == ["sw.js"] ->
                    let target =
                            if frontend.serviceWorker
                                then ["sw.js"]
                                else ["sw-cleanup.js"]
                     in serveFileTarget
                            frontend
                            target
                            "no-cache"
                            (Just "text/javascript")
                            request
                            respond
                | null segments || segments == ["index.html"] ->
                    serveIndex frontend request respond
                | otherwise ->
                    serveFileOrFallback frontend request segments respond

data StaticPath
    = StaticRoot
    | StaticDirectory [Text]
    | StaticFile [Text]

classifyPath :: Wai.Request -> Either () StaticPath
classifyPath request = do
    let rawPath = Wai.rawPathInfo request
        trailingSlash =
            not (ByteString.null rawPath)
                && ByteString.last rawPath == 47
        segments = trimTrailingSlash trailingSlash (Wai.pathInfo request)
        rawDoubleSlash = "//" `ByteString.isPrefixOf` rawPath
    if rawDoubleSlash || any isUnsafeSegment segments
        then Left ()
        else
            if null segments
                then Right StaticRoot
                else
                    if trailingSlash
                        then Right (StaticDirectory segments)
                        else Right (StaticFile segments)
  where
    trimTrailingSlash trailingSlash segments =
        case reverse segments of
            "" : rest | trailingSlash -> reverse rest
            _ -> segments

isUnsafeSegment :: Text -> Bool
isUnsafeSegment segment =
    Text.null segment
        || "." `Text.isPrefixOf` segment
        || Text.any unsafeCharacter segment
        || hasEncodedTraversal lowered
  where
    lowered = Text.toLower segment
    unsafeCharacter character =
        character == '/'
            || character == '\\'
            || character == '\0'
            || Char.isControl character

hasEncodedTraversal :: Text -> Bool
hasEncodedTraversal lowered =
    any
        (`Text.isInfixOf` lowered)
        ["%2e", "%2f", "%5c", "%00"]

isAssetPath :: [Text] -> Bool
isAssetPath segments =
    case segments of
        "assets" : _ -> True
        _ ->
            case reverse segments of
                lastSegment : _ -> Text.any (== '.') lastSegment
                [] -> False

acceptsHtml :: Wai.Request -> Bool
acceptsHtml request =
    any acceptsRange (concatMap parseAccept values)
  where
    values =
        [ value
        | (name, value) <- request.requestHeaders
        , name == HTTP.hAccept
        ]
    parseAccept value =
        fmap
            (Text.strip . Text.toLower . TextEncoding.decodeUtf8Lenient)
            (ByteString.split 44 value)
    acceptsRange range =
        case Text.splitOn ";" range of
            mediaType : parameters ->
                Text.strip mediaType `elem` ["text/html", "application/xhtml+xml"]
                    && not (any rejectsQuality parameters)
            [] -> False
    rejectsQuality parameter =
        case Text.stripPrefix "q=" (Text.strip parameter) of
            Nothing -> False
            Just quality ->
                let normalized = Text.strip quality
                 in not (Text.null normalized)
                        && Text.all (\character -> character == '0' || character == '.') normalized

resolveDirectoryOrFallback ::
    FrontendConfig ->
    Wai.Request ->
    [Text] ->
    (Wai.Response -> IO Wai.ResponseReceived) ->
    IO Wai.ResponseReceived
resolveDirectoryOrFallback frontend request segments respond = do
    resolution <- resolveEntry frontend.root segments
    case resolution of
        FileMissing | acceptsHtml request -> serveIndex frontend request respond
        _ -> respond (notFoundResponse request)

serveFileOrFallback ::
    FrontendConfig ->
    Wai.Request ->
    [Text] ->
    (Wai.Response -> IO Wai.ResponseReceived) ->
    IO Wai.ResponseReceived
serveFileOrFallback frontend request segments respond = do
    resolution <- resolveEntry frontend.root segments
    case resolution of
        FileFound canonicalRoot relativeSegments ->
            serveResolvedFile
                canonicalRoot
                relativeSegments
                (cacheControlFor segments)
                Nothing
                request
                respond
        FileDirectory -> respond (notFoundResponse request)
        FileRejected -> respond (notFoundResponse request)
        FileMissing
            | isAssetPath segments || not (acceptsHtml request) ->
                respond (notFoundResponse request)
            | otherwise -> serveIndex frontend request respond

serveFileTarget ::
    FrontendConfig ->
    [Text] ->
    ByteString ->
    Maybe ByteString ->
    Wai.Request ->
    (Wai.Response -> IO Wai.ResponseReceived) ->
    IO Wai.ResponseReceived
serveFileTarget frontend segments cacheControl mimeOverride request respond = do
    resolution <- resolveEntry frontend.root segments
    case resolution of
        FileFound canonicalRoot relativeSegments ->
            serveResolvedFile
                canonicalRoot
                relativeSegments
                cacheControl
                mimeOverride
                request
                respond
        FileDirectory -> respond (notFoundResponse request)
        FileMissing -> respond (notFoundResponse request)
        FileRejected -> respond (notFoundResponse request)

data FileResolution
    = FileFound FilePath [Text]
    | FileDirectory
    | FileMissing
    | FileRejected

resolveEntry :: Text -> [Text] -> IO FileResolution
resolveEntry configuredRoot segments = do
    rootResult <- canonicalizeSafe (Text.unpack configuredRoot)
    case rootResult of
        Nothing -> pure FileMissing
        Just canonicalRoot -> do
            let candidate =
                    foldl (</>) canonicalRoot (Text.unpack <$> segments)
            candidateResult <- canonicalizeSafe candidate
            case candidateResult of
                Nothing -> pure FileMissing
                Just canonicalCandidate
                    | not (withinRoot canonicalRoot canonicalCandidate) ->
                        pure FileRejected
                    | otherwise -> do
                        statusResult <- statusSafe canonicalCandidate
                        case statusResult of
                            Nothing -> pure FileMissing
                            Just status
                                | PosixFiles.isRegularFile status ->
                                    fileResolution canonicalRoot canonicalCandidate
                                | PosixFiles.isDirectory status -> pure FileDirectory
                                | otherwise -> pure FileRejected

fileResolution :: FilePath -> FilePath -> IO FileResolution
fileResolution canonicalRoot canonicalCandidate =
    let relativePath = makeRelative canonicalRoot canonicalCandidate
        relativeSegments = Text.pack <$> splitDirectories relativePath
     in if null relativeSegments || any isUnsafeSegment relativeSegments
            then pure FileRejected
            else pure (FileFound canonicalRoot relativeSegments)

canonicalizeSafe :: FilePath -> IO (Maybe FilePath)
canonicalizeSafe raw = do
    result <- try (Directory.canonicalizePath raw) :: IO (Either IOException FilePath)
    pure (either (const Nothing) Just result)

statusSafe :: FilePath -> IO (Maybe PosixFiles.FileStatus)
statusSafe path = do
    result <- try (PosixFiles.getFileStatus path) :: IO (Either IOException PosixFiles.FileStatus)
    pure (either (const Nothing) Just result)

withinRoot :: FilePath -> FilePath -> Bool
withinRoot canonicalRoot candidate =
    candidate /= canonicalRoot
        && addTrailingPathSeparator canonicalRoot `List.isPrefixOf` candidate

serveIndex ::
    FrontendConfig ->
    Wai.Request ->
    (Wai.Response -> IO Wai.ResponseReceived) ->
    IO Wai.ResponseReceived
serveIndex frontend request respond =
    serveFileTarget frontend ["index.html"] "no-cache" Nothing request respond

data FileMetadata = FileMetadata ByteString ByteString Integer Integer

serveResolvedFile ::
    FilePath ->
    [Text] ->
    ByteString ->
    Maybe ByteString ->
    Wai.Request ->
    (Wai.Response -> IO Wai.ResponseReceived) ->
    IO Wai.ResponseReceived
serveResolvedFile
    canonicalRoot
    relativeSegments
    cacheControl
    targetMimeOverride
    request
    respond = do
        metadataResult <- loadFileMetadata canonicalRoot relativeSegments
        case metadataResult of
            Nothing -> respond (notFoundResponse request)
            Just metadata@(FileMetadata etag lastModified _ _) -> do
                let baseRequest =
                        request
                            { Wai.pathInfo = relativeSegments
                            , Wai.requestHeaders =
                                filter (not . isStrippedHeader) request.requestHeaders
                            }
                    effectiveMime =
                        case targetMimeOverride of
                            Just mime -> Just mime
                            Nothing -> contentMimeOverride relativeSegments
                    settings = defaultWebAppSettings canonicalRoot
                    serveStatic rangeSelection preparedRequest =
                        staticApp settings preparedRequest $ \response ->
                            respond
                                ( applyFilePart
                                    rangeSelection
                                    metadata
                                    ( augmentStaticResponse
                                        cacheControl
                                        metadata
                                        effectiveMime
                                        response
                                    )
                                )
                if conditionalMatch request metadata
                    then respond (notModifiedResponse cacheControl etag lastModified)
                    else case rangePlan request metadata of
                        RangeNotSatisfiable ->
                            respond (unsatisfiableRangeResponse cacheControl metadata)
                        PartialResponse start end ->
                            let normalizedRange = formatRange start end
                             in serveStatic
                                    (PartialResponse start end)
                                    baseRequest
                                        { Wai.requestHeaders =
                                            ("Range", normalizedRange) : baseRequest.requestHeaders
                                        }
                        FullResponse ->
                            serveStatic FullResponse baseRequest

loadFileMetadata :: FilePath -> [Text] -> IO (Maybe FileMetadata)
loadFileMetadata canonicalRoot relativeSegments = do
    let path = foldl (</>) canonicalRoot (Text.unpack <$> relativeSegments)
    statusResult <- statusSafe path
    case statusResult of
        Nothing -> pure Nothing
        Just status -> do
            hashResult <-
                try (computeEtag path) :: IO (Either IOException ByteString)
            sizeResult <-
                try (Directory.getFileSize path) :: IO (Either IOException Integer)
            case (hashResult, sizeResult) of
                (Right etag, Right size) -> do
                    let modifiedSeconds =
                            floor (PosixFiles.modificationTimeHiRes status) :: Integer
                        lastModified = formatHttpDate modifiedSeconds
                    pure (Just (FileMetadata etag lastModified modifiedSeconds size))
                _ -> pure Nothing

computeEtag :: FilePath -> IO ByteString
computeEtag path =
    withBinaryFile path ReadMode $ \handle -> do
        contents <- LazyByteString.hGetContents handle
        let etag = "\"" <> hexEncode (MD5.hashlazy contents) <> "\""
        ByteString.length etag `seq` pure etag

hexEncode :: ByteString -> ByteString
hexEncode bytes =
    ByteString8.pack (concatMap encodeByte (ByteString.unpack bytes))
  where
    encodeByte byte =
        [ hexDigit (fromIntegral byte `div` 16)
        , hexDigit (fromIntegral byte `mod` 16)
        ]
    hexDigit :: Int -> Char
    hexDigit digit
        | digit < 10 = Char.chr (Char.ord '0' + digit)
        | otherwise = Char.chr (Char.ord 'a' + digit - 10)

formatHttpDate :: Integer -> ByteString
formatHttpDate seconds =
    ByteString8.pack $
        formatTime
            defaultTimeLocale
            "%a, %d %b %Y %H:%M:%S GMT"
            (posixSecondsToUTCTime (fromIntegral seconds))

isStrippedHeader :: (HTTP.HeaderName, ByteString) -> Bool
isStrippedHeader (name, _) =
    name == "If-None-Match"
        || name == "If-Modified-Since"
        || name == "Range"
        || name == "If-Range"

conditionalMatch :: Wai.Request -> FileMetadata -> Bool
conditionalMatch request (FileMetadata etag _ modifiedSeconds _) =
    case ifNoneMatchValues of
        [] ->
            maybe
                False
                (>= modifiedSeconds)
                (ifModifiedSince request)
        values ->
            any (matchesEtag etag) (concatMap splitIfNoneMatch values)
  where
    ifNoneMatchValues =
        [ value
        | (name, value) <- request.requestHeaders
        , name == "If-None-Match"
        ]

splitIfNoneMatch :: ByteString -> [ByteString]
splitIfNoneMatch = fmap trimOws . ByteString.split 44

matchesEtag :: ByteString -> ByteString -> Bool
matchesEtag etag rawTag =
    let tag = normalizeEtag rawTag
     in tag == "*" || tag == etag

normalizeEtag :: ByteString -> ByteString
normalizeEtag rawTag =
    let trimmed = trimOws rawTag
     in if "W/" `ByteString.isPrefixOf` trimmed
            then ByteString.drop 2 trimmed
            else trimmed

trimOws :: ByteString -> ByteString
trimOws raw =
    let front = ByteString.dropWhile isOws raw
     in ByteString.reverse (ByteString.dropWhile isOws (ByteString.reverse front))
  where
    isOws byte = byte == 32 || byte == 9

ifModifiedSince :: Wai.Request -> Maybe Integer
ifModifiedSince request =
    lookup "If-Modified-Since" request.requestHeaders >>= parseHttpDate

parseHttpDate :: ByteString -> Maybe Integer
parseHttpDate raw = do
    parsed <-
        parseTimeM
            True
            defaultTimeLocale
            "%a, %d %b %Y %H:%M:%S GMT"
            (ByteString8.unpack raw) ::
            Maybe UTCTime
    pure (floor (utcTimeToPOSIXSeconds parsed))

notModifiedResponse :: ByteString -> ByteString -> ByteString -> Wai.Response
notModifiedResponse cacheControl etag lastModified =
    Wai.responseLBS
        HTTP.status304
        [ (HTTP.hCacheControl, cacheControl)
        , ("X-Hedger-App", "1")
        , ("ETag", etag)
        , ("Last-Modified", lastModified)
        ]
        LazyByteString.empty

augmentStaticResponse ::
    ByteString ->
    FileMetadata ->
    Maybe ByteString ->
    Wai.Response ->
    Wai.Response
augmentStaticResponse cacheControl (FileMetadata etag lastModified _ _) mimeOverride response
    | HTTP.statusCode (Wai.responseStatus response) `notElem` [200, 206, 304] =
        response
    | otherwise =
        Wai.mapResponseHeaders addHeaders response
  where
    addHeaders existing =
        [ (HTTP.hCacheControl, cacheControl)
        , ("X-Hedger-App", "1")
        , ("ETag", etag)
        , ("Last-Modified", lastModified)
        ]
            <> maybe [] pure (fmap (\mime -> (HTTP.hContentType, mime)) mimeOverride)
            <> filter keepHeader existing
    keepHeader (name, _) =
        name /= HTTP.hCacheControl
            && name /= "Expires"
            && name /= "ETag"
            && name /= "Last-Modified"
            && not (mimeIsOverridden && name == HTTP.hContentType)
    mimeIsOverridden = mimeOverride /= Nothing

contentMimeOverride :: [Text] -> Maybe ByteString
contentMimeOverride segments =
    case reverse segments of
        lastSegment : _
            | Text.toLower lastSegment == "manifest.webmanifest" ->
                Just "application/manifest+json"
        _ -> Nothing

data RangePlan
    = FullResponse
    | PartialResponse Integer Integer
    | RangeNotSatisfiable
    deriving stock (Eq, Show)

data ParsedRange
    = ParsedSatisfiable Integer Integer
    | ParsedUnsatisfiable
    deriving stock (Eq, Show)

rangePlan :: Wai.Request -> FileMetadata -> RangePlan
rangePlan request metadata@(FileMetadata _ _ _ size) =
    case lookup "Range" request.requestHeaders of
        Nothing -> FullResponse
        Just rawRange
            | not (ifRangeMatches request metadata) -> FullResponse
            | otherwise ->
                case parseSingleRange rawRange size of
                    Nothing -> FullResponse
                    Just ParsedUnsatisfiable -> RangeNotSatisfiable
                    Just (ParsedSatisfiable start end) ->
                        PartialResponse start end

ifRangeMatches :: Wai.Request -> FileMetadata -> Bool
ifRangeMatches request (FileMetadata etag _ modifiedSeconds _) =
    case lookup "If-Range" request.requestHeaders of
        Nothing -> True
        Just raw ->
            let trimmed = trimOws raw
             in if "W/" `ByteString.isPrefixOf` trimmed
                    then False
                    else
                        if trimmed == etag
                            then True
                            else case parseHttpDate trimmed of
                                Just dateSeconds -> modifiedSeconds <= dateSeconds
                                Nothing -> False

parseSingleRange :: ByteString -> Integer -> Maybe ParsedRange
parseSingleRange rawRange size = do
    afterUnit <- ByteString8.stripPrefix "bytes=" (trimOws rawRange)
    let ranges = fmap trimOws (ByteString.split 44 afterUnit)
    case ranges of
        [single] -> parseRangeSpec single size
        _ -> Nothing

parseRangeSpec :: ByteString -> Integer -> Maybe ParsedRange
parseRangeSpec range size =
    case ByteString.split 45 range of
        [rawStart, rawEnd]
            | ByteString.null rawStart && not (ByteString.null rawEnd) -> do
                suffixLength <- parseNonNegative rawEnd
                if suffixLength <= 0
                    then Nothing
                    else
                        if size <= 0
                            then Just ParsedUnsatisfiable
                            else
                                let start = max 0 (size - suffixLength)
                                    end = size - 1
                                 in Just (ParsedSatisfiable start end)
            | not (ByteString.null rawStart) && ByteString.null rawEnd -> do
                start <- parseNonNegative rawStart
                if start >= size
                    then Just ParsedUnsatisfiable
                    else
                        let end = size - 1
                         in Just (ParsedSatisfiable start end)
            | not (ByteString.null rawStart) && not (ByteString.null rawEnd) -> do
                start <- parseNonNegative rawStart
                end <- parseNonNegative rawEnd
                if start > end
                    then Nothing
                    else
                        if start >= size
                            then Just ParsedUnsatisfiable
                            else
                                let clippedEnd = min end (size - 1)
                                 in Just (ParsedSatisfiable start clippedEnd)
        _ -> Nothing

formatRange :: Integer -> Integer -> ByteString
formatRange start end =
    ByteString8.pack ("bytes=" <> show start <> "-" <> show end)

applyFilePart :: RangePlan -> FileMetadata -> Wai.Response -> Wai.Response
applyFilePart selection (FileMetadata _ _ _ size) response =
    case (response, selection) of
        (WaiInternal.ResponseFile _ headers path Nothing, FullResponse) ->
            WaiInternal.ResponseFile
                HTTP.status200
                headers
                path
                (Just (WaiInternal.FilePart 0 size size))
        (WaiInternal.ResponseFile _ headers path Nothing, PartialResponse start end) ->
            let byteCount = end - start + 1
                headersWithRange =
                    if byteCount == size
                        then
                            ( "Content-Range"
                            , "bytes "
                                <> ByteString8.pack (show start)
                                <> "-"
                                <> ByteString8.pack (show end)
                                <> "/"
                                <> ByteString8.pack (show size)
                            )
                                : headers
                        else headers
             in WaiInternal.ResponseFile
                    HTTP.status206
                    headersWithRange
                    path
                    (Just (WaiInternal.FilePart start byteCount size))
        _ -> response

parseNonNegative :: ByteString -> Maybe Integer
parseNonNegative raw
    | ByteString.null raw = Nothing
    | ByteString.all isAsciiDigitByte raw =
        let value =
                ByteString.foldl'
                    (\accumulator byte -> accumulator * 10 + fromIntegral (byte - 48))
                    (0 :: Integer)
                    raw
         in Just value
    | otherwise = Nothing
  where
    isAsciiDigitByte byte = byte >= 48 && byte <= 57

unsatisfiableRangeResponse :: ByteString -> FileMetadata -> Wai.Response
unsatisfiableRangeResponse cacheControl (FileMetadata etag lastModified _ size) =
    Wai.responseLBS
        HTTP.status416
        [ (HTTP.hCacheControl, cacheControl)
        , ("X-Hedger-App", "1")
        , ("ETag", etag)
        , ("Last-Modified", lastModified)
        , ("Content-Range", "bytes */" <> ByteString8.pack (show size))
        , (HTTP.hContentLength, "0")
        ]
        LazyByteString.empty

cacheControlFor :: [Text] -> ByteString
cacheControlFor segments
    | isHashedAsset segments = "public, max-age=31536000, immutable"
    | otherwise = "no-cache"

isHashedAsset :: [Text] -> Bool
isHashedAsset segments =
    case segments of
        ["assets", filename] -> hasHashedName filename
        _ -> False

hasHashedName :: Text -> Bool
hasHashedName filename =
    case reverse (Text.splitOn "." filename) of
        extension : rest
            | validExtension extension && not (null rest) ->
                let stem = Text.intercalate "." (reverse rest)
                 in Text.toLower extension /= "map"
                        && hasHashSuffix stem
        _ -> False
  where
    validExtension extension =
        not (Text.null extension)
            && Text.all isAsciiAlphaNum extension

hasHashSuffix :: Text -> Bool
hasHashSuffix stem
    | Text.length stem < 10 = False
    | otherwise =
        let (prefix, suffix) = Text.splitAt (Text.length stem - 9) stem
         in case Text.uncons suffix of
                Just ('-', hashPart) ->
                    not (Text.null prefix)
                        && Text.length hashPart == 8
                        && Text.all isHashCharacter hashPart
                _ -> False

isHashCharacter :: Char -> Bool
isHashCharacter character =
    isAsciiAlphaNum character || character == '_' || character == '-'

isAsciiAlphaNum :: Char -> Bool
isAsciiAlphaNum character =
    (character >= 'a' && character <= 'z')
        || (character >= 'A' && character <= 'Z')
        || (character >= '0' && character <= '9')

runtimeConfigSource :: FrontendConfig -> ByteString
runtimeConfigSource frontend =
    "window.__HEDGER_CONFIG__ = "
        <> LazyByteString.toStrict
            ( Aeson.encode
                (Aeson.object ["serviceWorker" Aeson..= frontend.serviceWorker])
            )
        <> ";\n"

runtimeConfigResponse :: FrontendConfig -> Wai.Request -> Wai.Response
runtimeConfigResponse frontend request =
    dynamicResponse
        request
        [ (HTTP.hContentType, "text/javascript; charset=utf-8")
        , (HTTP.hCacheControl, "no-cache")
        , ("X-Hedger-App", "1")
        ]
        (runtimeConfigSource frontend)

dynamicResponse :: Wai.Request -> HTTP.ResponseHeaders -> ByteString -> Wai.Response
dynamicResponse request headers body =
    Wai.responseLBS
        HTTP.status200
        ((HTTP.hContentLength, ByteString8.pack (show (ByteString.length body))) : headers)
        (LazyByteString.fromStrict (if isHead request then ByteString.empty else body))

methodNotAllowedResponse :: Wai.Response
methodNotAllowedResponse =
    Wai.responseLBS
        HTTP.status405
        [ (HTTP.hContentType, "text/plain; charset=utf-8")
        , ("Allow", "GET, HEAD")
        ]
        "Only GET and HEAD are supported.\n"

notFoundResponse :: Wai.Request -> Wai.Response
notFoundResponse = plainResponse HTTP.status404 "Not found.\n"

plainResponse :: HTTP.Status -> ByteString -> Wai.Request -> Wai.Response
plainResponse status body request =
    Wai.responseLBS
        status
        [(HTTP.hContentType, "text/plain; charset=utf-8")]
        (LazyByteString.fromStrict (if isHead request then ByteString.empty else body))

isHead :: Wai.Request -> Bool
isHead request = request.requestMethod == HTTP.methodHead
