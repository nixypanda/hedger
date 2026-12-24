{- | Which files a journal refers to, found without parsing it.

hledger reports the files it read only when the whole journal loads, so a failed
load says nothing about which include could repair it. This scan answers that. It
may name more than hledger would read (an @include@ inside a comment block, for
example), which costs at most a needless reload attempt.
-}
module Hedger.Infrastructure.JournalIncludes (
    IncludeGlob (..),
    JournalSources (..),
    journalSources,
    matchesGlob,
    spansDirectories,
) where

import Control.Exception (ErrorCall, Handler (..), IOException, catch, catches)
import Control.Monad (filterM)
import Data.ByteString qualified as ByteString
import Data.Char qualified as Char
import Data.Foldable (foldlM)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TextEncoding
import Data.Text.Encoding.Error qualified as TextEncoding
import System.Directory qualified as Directory
import System.FilePath (joinPath, splitDirectories, takeDirectory, (</>))
import System.FilePath.Glob qualified as Glob

import Hledger.Read.JournalReader (splitReaderPrefix)
import Hledger.Utils.IO (expandGlob, expandPath)

data JournalSources = JournalSources
    { files :: Set FilePath
    -- ^ The root journal and everything it includes, whether or not it exists.
    , globs :: Set IncludeGlob
    -- ^ Patterns that a new file could match.
    }
    deriving stock (Eq, Show)

instance Semigroup JournalSources where
    left <> right =
        JournalSources
            { files = left.files <> right.files
            , globs = left.globs <> right.globs
            }

instance Monoid JournalSources where
    mempty = JournalSources{files = Set.empty, globs = Set.empty}

-- | An include pattern, split at the last directory that precedes any wildcard.
data IncludeGlob = IncludeGlob
    { base :: FilePath
    , pattern :: FilePath
    }
    deriving stock (Eq, Ord, Show)

matchesGlob :: IncludeGlob -> FilePath -> Bool
matchesGlob glob path =
    case Glob.tryCompileWith Glob.compDefault (glob.base </> glob.pattern) of
        Left _ -> False
        Right compiled -> Glob.match compiled path

-- | Whether matches can lie below the base's own entries.
spansDirectories :: IncludeGlob -> Bool
spansDirectories glob = length (splitDirectories glob.pattern) > 1

-- | Canonical paths of the files reachable from a root journal.
journalSources :: FilePath -> IO JournalSources
journalSources root = Directory.canonicalizePath root >>= visit mempty

visit :: JournalSources -> FilePath -> IO JournalSources
visit seen file
    | file `Set.member` seen.files = pure seen
    | otherwise = do
        contents <- orEmpty (ByteString.readFile file)
        let text = TextEncoding.decodeUtf8With TextEncoding.lenientDecode contents
        included <-
            foldMap
                (includedSources (takeDirectory file))
                (includePatterns (fromMaybe text (Text.stripPrefix "\xFEFF" text)))
        foldlM visit (seen <> included{files = Set.singleton file}) included.files

includePatterns :: Text -> [FilePath]
includePatterns = mapMaybe includePattern . Text.lines
  where
    includePattern line = do
        rest <- Text.stripPrefix "include" (withoutMarker line)
        (separator, _) <- Text.uncons rest
        let argument = Text.unpack (Text.strip (Text.takeWhile (/= ';') rest))
            (_, path) = splitReaderPrefix argument
        if Char.isSpace separator && not (null path) then Just path else Nothing
    withoutMarker line =
        case Text.uncons line of
            Just (marker, directive) | marker == '!' || marker == '@' -> directive
            _ -> line

includedSources :: FilePath -> FilePath -> IO JournalSources
includedSources directory path = do
    absolute <- orEmpty (expandPath directory path)
    case break isGlob (splitDirectories (recursiveFileNames absolute)) of
        ([], _) -> pure mempty
        (literal, []) -> literalFiles [joinPath literal]
        (literal, wildcards) -> do
            let base = joinPath literal
                pattern = joinPath wildcards
            baseExists <- Directory.doesDirectoryExist base
            if baseExists
                then do
                    canonicalBase <- Directory.canonicalizePath base
                    matched <- orEmpty (expandGlob directory (base </> pattern))
                    found <- filterM Directory.doesFileExist matched >>= literalFiles
                    let glob = IncludeGlob{base = canonicalBase, pattern}
                    linked <- linkedGlobs glob
                    pure (found <> mempty{globs = Set.insert glob linked})
                else literalFiles [base]
  where
    isGlob = any (`elem` ("*?[<" :: String))
    literalFiles paths = do
        canonical <- traverse Directory.canonicalizePath paths
        pure mempty{files = Set.fromList canonical}

{- | What is left of a pattern below each symbolic link it can pass through. Events
name the link's target, and a tree watch does not follow links. The search does not
look for further links behind a link reached by @**@, which could lead anywhere.
-}
linkedGlobs :: IncludeGlob -> IO (Set IncludeGlob)
linkedGlobs glob = descend glob.base (splitDirectories glob.pattern)
  where
    descend directory = \case
        wildcard : rest@(_ : _) -> do
            entries <- orEmpty (Directory.listDirectory directory)
            let recursive = wildcard == "**"
                remaining = if recursive then wildcard : rest else rest
                passes name = recursive || matchesGlob (IncludeGlob "" wildcard) name
            here <- if recursive then descend directory rest else pure Set.empty
            below <-
                foldMap
                    (enter recursive remaining . (directory </>))
                    (filter passes entries)
            pure (here <> below)
        _ -> pure Set.empty
    enter recursive remaining path = do
        isDirectory <- Directory.doesDirectoryExist path
        isLink <- if isDirectory then orFalse (Directory.pathIsSymbolicLink path) else pure False
        if
            | not isDirectory -> pure Set.empty
            | not isLink -> descend path remaining
            | otherwise -> do
                target <- Directory.canonicalizePath path
                further <- if recursive then pure Set.empty else descend target remaining
                let leadsToRoot = takeDirectory target == target
                    linked = IncludeGlob target (joinPath remaining)
                pure (if leadsToRoot then Set.empty else Set.insert linked further)
    orFalse action = action `catch` \(_ :: IOException) -> pure False

-- | hledger reads @**.journal@ as @**\/*.journal@.
recursiveFileNames :: FilePath -> FilePath
recursiveFileNames = \case
    '*' : '*' : next : rest
        | next /= '/' -> "**/*" <> recursiveFileNames (next : rest)
    character : rest -> character : recursiveFileNames rest
    [] -> []

{- | An unreadable file or an unusable pattern contributes nothing. The glob
library reports an invalid pattern with 'ErrorCall' rather than an 'IOException'.
-}
orEmpty :: (Monoid value) => IO value -> IO value
orEmpty action =
    action
        `catches` [ Handler (\(_ :: IOException) -> pure mempty)
                  , Handler (\(_ :: ErrorCall) -> pure mempty)
                  ]
