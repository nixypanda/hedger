{- | Shared host header, allowed-host, and listen-address validation.

Accepted @allowedHosts@ and request @Host@ syntax:

* a DNS hostname or IPv4 dotted-decimal address of ASCII letters, digits, and
  hyphens, with non-empty labels of 1-63 characters and a total length of at
  most 253 characters; dotted-numeric hosts must have four octets in 0-255
  without leading zeros;
* a bracketed IPv6 literal using the standard full or @::@ compressed forms,
  including an embedded IPv4 tail in the final group (the tail counts as two
  groups); @::@ must compress at least one group and may appear only once;
* an optional port suffix of ASCII digits between 1 and 65535 without leading
  zeros.

Host names and IPv6 literals are compared case-insensitively. An allowed entry
without a port matches any request port; an entry with a port requires an exact
port match. Unbracketed IPv6 literals, malformed brackets, whitespace, control
characters, non-ASCII characters, non-ASCII digits, and leading zeros are
rejected.

Listen addresses for the server accept Warp-compatible values only: a hostname,
IPv4 dotted-decimal address, bare IPv6 literal such as @::1@ or @::@, or the
wildcard @*@. Numeric-only listen addresses must be valid four-octet IPv4
addresses; values such as @123@, @01@, or @256@ are rejected. Bracketed IPv6
literals and wildcard variants such as @*4@ or @*6@ are rejected.
-}
module Hedger.Config.Host (
    HostPattern (..),
    matchesAllowedHost,
    parseAllowedHost,
    parseHostHeader,
    parseListenAddress,
) where

import Data.ByteString (ByteString)
import Data.Char qualified as Char
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TextEncoding

-- | A parsed host value, optionally qualified by a port.
data HostPattern = HostPattern Text (Maybe Int)
    deriving stock (Eq, Show)

matchesAllowedHost :: HostPattern -> HostPattern -> Bool
matchesAllowedHost (HostPattern allowedName allowedPort) (HostPattern requestName requestPort) =
    allowedName == requestName
        && case allowedPort of
            Nothing -> True
            Just port -> requestPort == Just port

parseAllowedHost :: Text -> Either Text HostPattern
parseAllowedHost = parseHostText

parseHostHeader :: ByteString -> Either Text HostPattern
parseHostHeader raw =
    case TextEncoding.decodeUtf8' raw of
        Left _ -> Left "host header must be valid UTF-8 ASCII host text"
        Right decoded -> parseHostText (Text.strip decoded)

parseListenAddress :: Text -> Either Text Text
parseListenAddress raw
    | Text.null raw =
        Left "Listen address must not be empty."
    | Text.any invalidHostCharacter raw =
        Left "Listen address must not contain whitespace, control, or non-ASCII characters."
    | raw == "*" = Right "*"
    | "*" `Text.isInfixOf` raw =
        Left "Listen address wildcard must be exactly \"*\"."
    | Text.any (`elem` ['[', ']']) raw =
        Left "Listen address must not use brackets; use a bare IPv6 address such as ::1."
    | ":" `Text.isInfixOf` raw =
        if isValidIpv6Literal raw
            then Right (Text.toLower raw)
            else
                Left
                    ( "Listen address must be a hostname, IPv4 address, "
                        <> "bare IPv6 address, or \"*\"."
                    )
    | otherwise =
        if all (Text.all isAsciiDigit) (Text.splitOn "." raw)
            then
                if isValidIpv4Group raw
                    then Right (Text.toLower raw)
                    else
                        Left
                            ( "Listen address numeric host must be a valid "
                                <> "four-octet IPv4 address without leading zeros."
                            )
            else do
                validateHostPart raw
                Right (Text.toLower raw)

parseHostText :: Text -> Either Text HostPattern
parseHostText raw
    | Text.null raw = Left "host must not be empty"
    | Text.any invalidHostCharacter raw =
        Left "host must not contain whitespace, control, or non-ASCII characters"
    | "[" `Text.isPrefixOf` raw = parseBracketedHost raw
    | Text.any (`elem` ['[', ']']) raw =
        Left "bracketed IPv6 host has mismatched brackets"
    | otherwise = parseUnbracketedHost raw

parseBracketedHost :: Text -> Either Text HostPattern
parseBracketedHost raw =
    case Text.breakOn "]" raw of
        (bracketed, rest)
            | Text.null bracketed -> Left "bracketed IPv6 host must not be empty"
            | not ("]" `Text.isPrefixOf` rest) ->
                Left "bracketed IPv6 host is missing its closing bracket"
            | otherwise -> do
                let host = Text.drop 1 bracketed
                    afterBracket = Text.drop 1 rest
                if Text.null host
                    then Left "bracketed IPv6 host must not be empty"
                    else
                        if not (isValidIpv6Literal host)
                            then Left "bracketed host must be a valid IPv6 literal"
                            else case afterBracket of
                                "" ->
                                    Right
                                        ( HostPattern
                                            ("[" <> Text.toLower host <> "]")
                                            Nothing
                                        )
                                _ ->
                                    case Text.stripPrefix ":" afterBracket of
                                        Nothing ->
                                            Left "malformed suffix after bracketed IPv6 host"
                                        Just rawPort -> do
                                            port <- parsePort rawPort
                                            Right
                                                ( HostPattern
                                                    ("[" <> Text.toLower host <> "]")
                                                    (Just port)
                                                )

parseUnbracketedHost :: Text -> Either Text HostPattern
parseUnbracketedHost raw =
    case Text.splitOn ":" raw of
        [host] -> do
            validateHostPart host
            Right (HostPattern (Text.toLower host) Nothing)
        [host, rawPort] -> do
            validateHostPart host
            port <- parsePort rawPort
            Right (HostPattern (Text.toLower host) (Just port))
        _ -> Left "IPv6 hosts must be enclosed in square brackets"

validateHostPart :: Text -> Either Text ()
validateHostPart host
    | Text.null host = Left "host must not be empty"
    | Text.length host > 253 = Left "host name must be at most 253 characters"
    | Text.any (== '.') host && any (Text.null) labels =
        Left "host name must not contain empty labels"
    | any invalidLabel labels =
        Left "host labels must be 1-63 ASCII letters, digits, or internal hyphens"
    | isNumericDottedHost && not (isValidIpv4Group host) =
        Left "IPv4 addresses must have four octets 0-255 without leading zeros"
    | otherwise = Right ()
  where
    labels = Text.splitOn "." host
    isNumericDottedHost =
        Text.any (== '.') host && all (Text.all isAsciiDigit) labels
    invalidLabel label =
        Text.null label
            || Text.length label > 63
            || not (Text.all isLabelCharacter label)
            || "-" `Text.isPrefixOf` label
            || "-" `Text.isSuffixOf` label
    isLabelCharacter character =
        isAsciiAlpha character
            || isAsciiDigit character
            || character == '-'

isValidIpv6Literal :: Text -> Bool
isValidIpv6Literal host =
    case Text.splitOn "::" host of
        [single] ->
            let groups = Text.splitOn ":" single
             in groupListWeight True groups == Just 8
        [left, right] ->
            let leftGroups = splitExplicitGroups left
                rightGroups = splitExplicitGroups right
                allowIpv4 = not (Text.null right)
             in case groupListWeight allowIpv4 (leftGroups <> rightGroups) of
                    Just weight -> weight < 8
                    Nothing -> False
        _ -> False

splitExplicitGroups :: Text -> [Text]
splitExplicitGroups part
    | Text.null part = []
    | otherwise = Text.splitOn ":" part

groupListWeight :: Bool -> [Text] -> Maybe Int
groupListWeight allowIpv4 groups =
    case reverse groups of
        [] -> Just 0
        lastGroup : earlierReversed -> do
            earlierWeights <- traverse hexGroupWeight (reverse earlierReversed)
            lastWeight <- lastGroupWeight lastGroup
            pure (sum earlierWeights + lastWeight)
  where
    lastGroupWeight group
        | Text.any (== '.') group =
            if allowIpv4 && isValidIpv4Group group
                then Just 2
                else Nothing
        | otherwise = hexGroupWeight group
    hexGroupWeight group
        | isValidHexGroup group = Just 1
        | otherwise = Nothing

isValidHexGroup :: Text -> Bool
isValidHexGroup group =
    not (Text.null group)
        && Text.length group <= 4
        && Text.all isAsciiHexDigit group

isValidIpv4Group :: Text -> Bool
isValidIpv4Group group =
    case Text.splitOn "." group of
        [first, second, third, fourth] ->
            all isValidIpv4Octet [first, second, third, fourth]
        _ -> False

isValidIpv4Octet :: Text -> Bool
isValidIpv4Octet octet =
    not (Text.null octet)
        && Text.length octet <= 3
        && Text.all isAsciiDigit octet
        && not (Text.length octet > 1 && Text.head octet == '0')
        && ipv4OctetValue octet <= 255

ipv4OctetValue :: Text -> Int
ipv4OctetValue octet =
    Text.foldl'
        (\accumulator character -> accumulator * 10 + Char.ord character - Char.ord '0')
        0
        octet

parsePort :: Text -> Either Text Int
parsePort raw
    | Text.null raw = Left "port must not be empty"
    | Text.length raw > 1 && Text.head raw == '0' =
        Left "port must not have leading zeros"
    | Text.length raw > 5 || not (Text.all isAsciiDigit raw) =
        Left "port must contain only ASCII digits between 1 and 65535"
    | value < 1 || value > 65535 =
        Left "port must be between 1 and 65535"
    | otherwise = Right value
  where
    value = Text.foldl' (\accumulator character -> accumulator * 10 + digitValue character) 0 raw
    digitValue character = Char.ord character - Char.ord '0'

invalidHostCharacter :: Char -> Bool
invalidHostCharacter character =
    Char.isSpace character
        || Char.isControl character
        || not (Char.ord character < 128)

isAsciiHexDigit :: Char -> Bool
isAsciiHexDigit character =
    isAsciiDigit character
        || (character >= 'a' && character <= 'f')
        || (character >= 'A' && character <= 'F')

isAsciiAlpha :: Char -> Bool
isAsciiAlpha character =
    (character >= 'a' && character <= 'z')
        || (character >= 'A' && character <= 'Z')

isAsciiDigit :: Char -> Bool
isAsciiDigit character = character >= '0' && character <= '9'
