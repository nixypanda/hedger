module Hedger.Interface.HTTP.Core.Middleware (
    hostRestrictionMiddleware,
    requestContextMiddleware,
    requestIsApi,
) where

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as ByteString
import Data.Char qualified as Char
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TextEncoding
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai

import Hedger.Config.Host qualified as Host
import Hedger.Domain.Error (AppError (..))
import Hedger.Interface.HTTP.Core.Errors (
    ErrorEnvelope (..),
    ErrorPayload (..),
    appErrorStatus,
    toEnvelope,
 )

requestContextMiddleware :: Wai.Middleware
requestContextMiddleware app request respond = do
    requestId <- chooseRequestId request.requestHeaders
    let requestWithId =
            request
                { Wai.requestHeaders =
                    ("X-Request-ID", TextEncoding.encodeUtf8 requestId) : request.requestHeaders
                }
    app requestWithId $ \response ->
        respond . Wai.mapResponseHeaders (("X-Request-ID", TextEncoding.encodeUtf8 requestId) :) $
            normalizeServantError requestId request response

requestIsApi :: Wai.Request -> Bool
requestIsApi request =
    case Wai.pathInfo request of
        "api" : _ -> True
        _ -> False

{- | Enforce the optional frontend @allowedHosts@ list for every route, API and
static alike. An empty list preserves permissive behavior.

A missing, malformed, duplicate, or disallowed @Host@ receives @403@: API
requests get the JSON error envelope with code @host_not_allowed@, while static
requests get a plain-text @403@. The outer request context still attaches
@X-Request-ID@.

Host matching uses the shared parser in "Hedger.Config.Host": hostnames and
bracketed IPv6 literals are compared case-insensitively. An allowed entry
without a port matches any request port; an entry with a port requires an exact
@host:port@ match.
-}
hostRestrictionMiddleware :: [Text] -> Wai.Middleware
hostRestrictionMiddleware [] app request respond = app request respond
hostRestrictionMiddleware allowedHosts app request respond
    | hostAllowed allowedHosts request = app request respond
    | requestIsApi request = respond (hostNotAllowedJson request)
    | otherwise = respond (hostNotAllowedPlain request)

hostAllowed :: [Text] -> Wai.Request -> Bool
hostAllowed allowedHosts request =
    case hostHeaders of
        [rawHost] ->
            case Host.parseHostHeader rawHost of
                Left _ -> False
                Right requestHost ->
                    any (matchesAllowedEntry requestHost) allowedHosts
        _ -> False
  where
    hostHeaders =
        [ value
        | (name, value) <- request.requestHeaders
        , name == "Host"
        ]

matchesAllowedEntry :: Host.HostPattern -> Text -> Bool
matchesAllowedEntry requestHost allowedEntry =
    case Host.parseAllowedHost allowedEntry of
        Left _ -> False
        Right allowedHost -> Host.matchesAllowedHost allowedHost requestHost

hostNotAllowedJson :: Wai.Request -> Wai.Response
hostNotAllowedJson request =
    Wai.responseLBS
        HTTP.status403
        [(HTTP.hContentType, "application/json; charset=utf-8")]
        ( Aeson.encode
            ( ErrorEnvelope
                { error =
                    ErrorPayload
                        { code = "host_not_allowed"
                        , message = "The request host is not allowed."
                        , requestId = requestIdFor request
                        , details = Nothing
                        }
                }
            )
        )

hostNotAllowedPlain :: Wai.Request -> Wai.Response
hostNotAllowedPlain request =
    Wai.responseLBS
        HTTP.status403
        [(HTTP.hContentType, "text/plain; charset=utf-8")]
        (if request.requestMethod == HTTP.methodHead then "" else "Host is not allowed.\n")

requestIdFor :: Wai.Request -> Text
requestIdFor request =
    maybe
        "request-id-missing"
        (either (const "request-id-missing") id . TextEncoding.decodeUtf8')
        (lookup "X-Request-ID" request.requestHeaders)

normalizeServantError :: Text -> Wai.Request -> Wai.Response -> Wai.Response
normalizeServantError requestId request response
    | not (requestIsApi request) = response
    | HTTP.statusCode status == 404 && not (isJson response) = envelope404
    | HTTP.statusCode status == 405 && not (isJson response) = envelope405
    | HTTP.statusCode status == 400 && not (isJson response) =
        envelope (InvalidRequest "The request could not be decoded.")
    | HTTP.statusCode status >= 500 && not (isJson response) = envelope InternalError
    | otherwise = response
  where
    status = Wai.responseStatus response
    envelope appError =
        Wai.responseLBS
            (appErrorStatus appError)
            [(HTTP.hContentType, "application/json; charset=utf-8")]
            (Aeson.encode (toEnvelope requestId appError))
    envelope404 =
        Wai.responseLBS
            HTTP.status404
            [(HTTP.hContentType, "application/json; charset=utf-8")]
            (Aeson.encode (routeEnvelope "not_found" "Requested API route does not exist."))
    envelope405 =
        Wai.responseLBS
            HTTP.status405
            [(HTTP.hContentType, "application/json; charset=utf-8")]
            ( Aeson.encode
                (routeEnvelope "method_not_allowed" "Requested method is not supported for route.")
            )
    routeEnvelope :: Text -> Text -> ErrorEnvelope
    routeEnvelope code message =
        ErrorEnvelope
            { error =
                ErrorPayload
                    { code = code
                    , message = message
                    , requestId = requestId
                    , details = Nothing
                    }
            }

isJson :: Wai.Response -> Bool
isJson response =
    maybe
        False
        (ByteString.isPrefixOf "application/json")
        (lookup HTTP.hContentType (Wai.responseHeaders response))

chooseRequestId :: HTTP.RequestHeaders -> IO Text
chooseRequestId headers =
    case suppliedIds of
        [single] -> maybe generateRequestId pure (validRequestId single)
        _ -> generateRequestId
  where
    suppliedIds =
        [ value
        | (name, value) <- headers
        , name == "X-Request-ID"
        ]

validRequestId :: ByteString.ByteString -> Maybe Text
validRequestId raw =
    case TextEncoding.decodeUtf8' raw of
        Left _ -> Nothing
        Right decoded
            | Text.null decoded || Text.length decoded > 128 -> Nothing
            | Text.all validRequestIdCharacter decoded -> Just decoded
            | otherwise -> Nothing
  where
    validRequestIdCharacter character =
        let code = Char.ord character
         in code >= 0x21 && code <= 0x7e

generateRequestId :: IO Text
generateRequestId = UUID.toText <$> UUID.nextRandom
