{- | A directory of files, one file per key. This is how Kubernetes mounts
a @ConfigMap@ or @Secret@, how Docker and Swarm mount secrets
(@\/run\/secrets@), and how systemd passes credentials
(@$CREDENTIALS_DIRECTORY@):

> F.merge (Directory.directory "/etc/app/config")        -- ConfigMap volume
> F.merge (Directory.directory "/var/run/secrets/app")   -- Secret volume

With the files

> /etc/app/config/port         containing  8080
> /etc/app/config/db__url      containing  postgres://db/app

and @'split' "__"@, the configuration is @port = 8080@ and
@db.url = "postgres:\/\/db\/app"@.

* The file name is the key; the contents are the value. Exactly one
  trailing newline is removed (see 'keepTrailingNewline'), because
  editors and @echo@ add one and a secret with a newline in it is
  almost never intended.
* Values are parsed like environment variables: @8080@ is a number,
  @true@ a boolean. The original text is kept, so a 'Data.Text.Text'
  field still receives @007@ verbatim. Use 'unparsed' to keep every
  value a string.
* Names starting with a dot are skipped. That is what makes
  Kubernetes' volume layout work: it publishes @key -> ..data\/key@
  and @..data -> ..\<timestamp\>@, and the dot-names are bookkeeping.
* Sub-directories nest: @db\/url@ is @db.url@.
* Symbolic links are followed, but only to places inside the directory.
  A link that points elsewhere (for instance @key -> \/etc\/passwd@) is
  reported instead of read, so an untrusted directory cannot be used to
  read arbitrary files. Link cycles are reported too.
* Named pipes are refused (opening one would hang start-up), the total
  size is bounded by 'Figment.Limits.maxBytes', the number of files by
  'Figment.Limits.maxNodes' and the nesting by 'Figment.Limits.maxDepth'.
* Names that are not valid UTF-8, contents that are not valid UTF-8,
  and keys that conflict (@a@ and @a\/b@) are errors, not silently
  dropped or corrupted.
-}
module Figment.Provider.Directory (
    Directory,
    directory,
    required,
    split,
    unparsed,
    keepTrailingNewline,
    inProfile,
    global,
) where

import Control.Exception (Exception, IOException, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.ByteString qualified as BS
import Data.IORef
import Data.List (isPrefixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TE
import System.Directory (
    canonicalizePath,
    doesDirectoryExist,
    doesPathExist,
    listDirectory,
 )
import System.FilePath (splitDirectories, (</>))

import Figment.Core
import Figment.Error
import Figment.Internal.File (ReadOutcome (..), isFifo, readBounded)
import Figment.Internal.Nest
import Figment.Internal.Text (isUndecodable)
import Figment.Internal.ValueParser (parseValue)
import Figment.Limits
import Figment.Metadata
import Figment.Path
import Figment.Profile
import Figment.Value

-- | A directory as a configuration source; build with 'directory'.
data Directory = Directory
    { dirPath :: !FilePath
    , dirRequired :: !Bool
    , dirSplit :: !(Maybe Text)
    , dirParsed :: !Bool
    , dirKeepNewline :: !Bool
    , dirProfile :: !Profile
    }

{- | Every file in the directory, one key each. A directory that does not
exist contributes nothing; combine with 'required' to make that an
error.
-}
directory :: FilePath -> Directory
directory p = Directory p False Nothing True False Default

-- | Fail if the directory does not exist.
required :: Directory -> Directory
required d = d{dirRequired = True}

{- | Nest on a separator inside file names: with @split \"__\"@ the file
@db__url@ is @db.url@. An empty separator is ignored.
-}
split :: Text -> Directory -> Directory
split sep d
    | Text.null sep = d
    | otherwise = d{dirSplit = Just sep}

-- | Do not parse values: every value is a string.
unparsed :: Directory -> Directory
unparsed d = d{dirParsed = False}

-- | Keep the final newline of each file (by default one is removed).
keepTrailingNewline :: Directory -> Directory
keepTrailingNewline d = d{dirKeepNewline = True}

-- | Put the values in a profile (default 'Default').
inProfile :: Profile -> Directory -> Directory
inProfile p d = d{dirProfile = p}

-- | Put the values in the 'Global' profile, overriding every profile.
global :: Directory -> Directory
global = inProfile Global

-- | A limit was hit: stop reading at once.
newtype Stop = Stop ConfigError
    deriving stock (Show)

instance Exception Stop

instance Provider Directory where
    metadata d =
        withInterpolater
            (\_ p -> Text.pack (dirPath d) <> "/" <> Text.intercalate (fromMaybe "/" (dirSplit d)) [k | Key k <- segments p])
            (fileMetadata "directory" (dirPath d))
    provide lim d = do
        let meta = metadata d
            failure e = pure (Left (single (withMetadata (Just meta) e)))
            io e = failure (configError (IoError (Text.pack (show (e :: IOException)))))
        found <- try (doesDirectoryExist (dirPath d))
        case found of
            Left e -> io e
            Right False -> do
                -- a plain file, or nothing at all?
                present <- try (doesPathExist (dirPath d))
                case present of
                    Left e -> io e
                    Right True -> failure (configError (IoError (Text.pack (dirPath d) <> " is not a directory")))
                    Right False
                        | dirRequired d -> failure (configError (IoError ("directory not found: " <> Text.pack (dirPath d))))
                        | otherwise -> pure (Right Map.empty)
            Right True -> do
                r <- try (try (readTree lim d meta))
                case r of
                    Left (Stop e) -> failure e
                    Right (Left e) -> io e
                    Right (Right built) -> pure built

data Found
    = -- | file name (for messages), key segments, value
      Found !Text ![Text] !Value

{- | Read the whole tree. Per-file problems are collected; hitting a
limit stops the read.
-}
readTree :: Limits -> Directory -> Metadata -> IO (Either ConfigErrors (Map.Map Profile Dict))
readTree lim d meta = do
    rootCanon <- canonicalizePath (dirPath d)
    found <- newIORef []
    errs <- newIORef []
    files <- newIORef (0 :: Int)
    remaining <- newIORef (maxBytes lim)
    let report segs e = modifyIORef' errs (withMetadata (Just meta) (atPath (fromSegments (map Key segs)) e) :)
        walk dir segs ancestors = do
            names <- sort <$> listDirectory dir
            forM_ names $ \name -> unless ("." `isPrefixOf` name) $ do
                let full = dir </> name
                    shown = Text.pack name
                if any isUndecodable name
                    then report segs (configError (SyntaxError ("the file name " <> Text.pack (show name) <> " is not valid UTF-8")))
                    else do
                        let pieces = maybe [shown] (`Text.splitOn` shown) (dirSplit d)
                            here = segs ++ pieces
                        if any Text.null pieces
                            then report here (configError (Message ("the file name " <> shown <> " has an empty key segment")))
                            else do
                                canon <- canonicalizePath full
                                isDir <- doesDirectoryExist full
                                if not (inside rootCanon canon)
                                    then report here (configError (Message ("a link that leads outside the directory (to " <> Text.pack canon <> ")")))
                                    else
                                        if isDir
                                            then
                                                if canon `elem` ancestors
                                                    then report here (configError (Message "a link that leads back into a directory being read (a cycle)"))
                                                    else
                                                        if length here >= maxDepth lim
                                                            then throwIO (Stop (atPath (fromSegments (map Key here)) (configError (DepthExceeded (maxDepth lim)))))
                                                            else walk full here (canon : ancestors)
                                            else file full shown here
        file full shown here = do
            n <- atomicModifyIORef' files (\c -> (c + 1, c + 1))
            when (n > maxNodes lim) $
                throwIO (Stop (configError (TooManyNodes (maxNodes lim))))
            when (length here > maxDepth lim) $
                throwIO (Stop (atPath (fromSegments (map Key here)) (configError (DepthExceeded (maxDepth lim)))))
            exists <- doesPathExist full
            pipe <- isFifo full
            if not exists
                then report here (configError (IoError "a link that leads nowhere"))
                else
                    if pipe
                        then report here (configError (IoError "a named pipe (FIFO); opening it would block until a writer appears, so Figment refuses to read it"))
                        else do
                            budget <- readIORef remaining
                            outcome <- try (readBounded budget full)
                            case outcome of
                                Left e -> report here (configError (IoError (Text.pack (show (e :: IOException)))))
                                Right TooBig -> throwIO (Stop (configError (TooManyBytes (maxBytes lim))))
                                Right (Contents bytes) -> do
                                    writeIORef remaining (budget - BS.length bytes)
                                    case TE.decodeUtf8' bytes of
                                        Left _ -> report here (configError (SyntaxError "the contents are not valid UTF-8"))
                                        Right t0 -> do
                                            let t = if dirKeepNewline d then t0 else dropNewline t0
                                                at = atPath (fromSegments (map Key here))
                                                parsedValue
                                                    | dirParsed d = parseValue lim t
                                                    | otherwise = Right (Value untagged{tagRaw = Just t} (String t))
                                            case parsedValue of
                                                Left e -> modifyIORef' errs (withMetadata (Just meta) (at e) :)
                                                Right v -> modifyIORef' found (Found shown here v :)
    walk (dirPath d) [] [rootCanon]
    failures <- readIORef errs
    case fromErrorList (reverse failures) of
        Just es -> pure (Left es)
        Nothing -> do
            entries <- reverse <$> readIORef found
            pure $ case nest RejectDuplicates [(name, segs, v) | Found name segs v <- entries] of
                Left es -> Left (fromMaybe es (fromErrorList (map (withMetadata (Just meta)) (errorList es))))
                Right top -> case withinLimits lim top of
                    Left es -> Left (fromMaybe es (fromErrorList (map (withMetadata (Just meta)) (errorList es))))
                    Right ok -> Right (Map.singleton (dirProfile d) (Map.map (retag meta (dirProfile d)) ok))

-- | Is a (canonical) path at or below the (canonical) root?
inside :: FilePath -> FilePath -> Bool
inside rootCanon p = splitDirectories rootCanon `isPrefixOf` splitDirectories p

-- | Remove exactly one trailing line ending.
dropNewline :: Text -> Text
dropNewline t = case Text.stripSuffix "\r\n" t of
    Just r -> r
    Nothing -> fromMaybe t (Text.stripSuffix "\n" t)
