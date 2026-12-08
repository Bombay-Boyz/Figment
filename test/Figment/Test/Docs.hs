{- | The documentation cannot drift from the code.

Every Haskell block in @README.md@ and @docs\/*.md@ is copied from a
marked region of a module under @test\/Docs@ that this suite compiles
(and runs), and the output samples shown in the documents are compared
with what the code really prints. @scripts\/sync-docs.py@ rewrites the
documents from the code; this module is the check.

A document marks a block with a comment on the line before it:

> <!-- snippet: NAME -->   the next block is region NAME of a test\/Docs module
> <!-- file: PATH -->      the next block is the file PATH, relative to the package

In a module, a region runs from @-- snippet: NAME@ to
@-- end snippet@ (regions with the same name are joined, and the
indentation of the marker is removed). A block of Haskell that carries
neither marker is an error unless its fence says @haskell skip@.
-}
module Figment.Test.Docs (tests, regenerate) where

import Control.Monad (forM, unless, when)
import Data.Function ((&))
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as TIO
import System.Directory (doesFileExist, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath (takeExtension, (</>))
import Test.Tasty
import Test.Tasty.HUnit

import Docs.Extending qualified as Extending
import Docs.Partial qualified as Partial
import Docs.QuickStart qualified as QuickStart
import Docs.Runtime qualified as Runtime
import Docs.Schema qualified as DocSchema
import Docs.Service
import Figment qualified as F
import Figment.Jail qualified as Jail
import Figment.Provider.Env qualified as Env
import Figment.Runtime qualified as RT
import Figment.Schema qualified as Schema

{- | The package root is resolved by the caller before any jail changes
the working directory.
-}
tests :: FilePath -> TestTree
tests root =
    testGroup
        "documentation"
        [ testGroup "documents match the code" [checkDocuments root]
        , testGroup "samples match the output" (samples root)
        , testGroup "examples" (examples root)
        , Extending.tests
        ]

{- | The names of the files a regeneration would write (used by the
update switch below).
-}
regenerate :: IO Bool
regenerate = (== Just "1") <$> lookupEnv "FIGMENT_UPDATE_DOCS"

-- Checking the documents ----------------------------------------------------

data Marker = SnippetOf Text | FileOf FilePath
    deriving stock (Show)

data Block = Block
    { blockFile :: FilePath
    , blockLine :: Int
    , blockInfo :: Text
    , blockMarker :: Maybe Marker
    , blockBody :: [Text]
    }

checkDocuments :: FilePath -> TestTree
checkDocuments root = testCase "every Haskell block and every sample is a copy of compiled code" $ do
    modules <- sort . filter ((== ".hs") . takeExtension) <$> listDirectory (root </> "test" </> "Docs")
    snippetSets <- forM modules $ \m -> snippetsIn <$> TIO.readFile (root </> "test" </> "Docs" </> m)
    let snippets = Map.unionsWith (<>) snippetSets
    docs <- sort . filter ((== ".md") . takeExtension) <$> listDirectory (root </> "docs")
    let files = "README.md" : map ("docs" </>) docs
    blocks <- concat <$> forM files (\f -> blocksIn f <$> TIO.readFile (root </> f))
    problems <- fmap concat . forM blocks $ \b -> case blockMarker b of
        Just (SnippetOf name) -> pure $ case Map.lookup name snippets of
            Nothing -> [where_ b <> "refers to the unknown snippet `" <> Text.unpack name <> "`"]
            Just expected
                | trimBlank (blockBody b) == trimBlank expected -> []
                | otherwise -> [where_ b <> "differs from snippet `" <> Text.unpack name <> "`; run: python3 scripts/sync-docs.py"]
        Just (FileOf path) -> do
            exists <- doesFileExist (root </> path)
            if not exists
                then pure [where_ b <> "refers to the missing file " <> path]
                else do
                    contents <- TIO.readFile (root </> path)
                    pure
                        [ where_ b <> "differs from " <> path <> "; run: python3 scripts/sync-docs.py"
                        | trimBlank (blockBody b) /= trimBlank (map Text.stripEnd (Text.lines contents))
                        ]
        Nothing
            | firstWord (blockInfo b) == "haskell" && "skip" `notElem` drop 1 (Text.words (blockInfo b)) ->
                pure [where_ b <> "is a Haskell block that is not tied to compiled code: add a `<!-- snippet: NAME -->` marker, or write `haskell skip` on the fence"]
            | otherwise -> pure []
    unless (null problems) $ assertFailure (unlines problems)
    let checked = length [() | b <- blocks, Just _ <- [blockMarker b]]
    assertBool ("only " <> show checked <> " blocks were checked; the checker may be broken") (checked >= 25)
  where
    where_ b = blockFile b <> ":" <> show (blockLine b) <> ": block "
    firstWord = fromMaybe "" . safeHead . Text.words
    safeHead xs = case xs of
        [] -> Nothing
        x : _ -> Just x

-- | Regions of a Haskell module, by name, with the marker's indentation removed.
snippetsIn :: Text -> Map.Map Text [Text]
snippetsIn = go Nothing . Text.lines
  where
    go _ [] = Map.empty
    go cur (l : ls) =
        let stripped = Text.strip l
         in case Text.stripPrefix "-- snippet: " stripped of
                Just name -> go (Just (Text.strip name, Text.length (Text.takeWhile (== ' ') l))) ls
                Nothing
                    | stripped == "-- end snippet" -> go Nothing ls
                    | otherwise -> case cur of
                        Nothing -> go cur ls
                        Just (name, indent) ->
                            Map.insertWith (<>) name [Text.stripEnd (dropIndent indent l)] (go cur ls)
    dropIndent n t = let (sp, rest) = Text.span (== ' ') t in Text.drop n sp <> rest

blocksIn :: FilePath -> Text -> [Block]
blocksIn file = go 1 Nothing . Text.lines
  where
    go _ _ [] = []
    go n marker (l : ls)
        | Just m <- parseMarker l = go (n + 1) (Just m) ls
        | Just info <- Text.stripPrefix "```" (Text.stripStart l) =
            let (body, rest) = break ((== "```") . Text.strip) ls
             in Block file n (Text.strip info) marker (map Text.stripEnd body)
                    : go (n + length body + 2) Nothing (drop 1 rest)
        | Text.null (Text.strip l) = go (n + 1) marker ls
        | otherwise = go (n + 1) Nothing ls
    parseMarker l = case Text.stripPrefix "<!-- " (Text.strip l) >>= Text.stripSuffix " -->" of
        Just inner
            | Just name <- Text.stripPrefix "snippet: " inner -> Just (SnippetOf (Text.strip name))
            | Just path <- Text.stripPrefix "file: " inner -> Just (FileOf (Text.unpack (Text.strip path)))
        _ -> Nothing

trimBlank :: [Text] -> [Text]
trimBlank = dropWhileEnd' Text.null . dropWhile Text.null . map Text.stripEnd
  where
    dropWhileEnd' p = reverse . dropWhile p . reverse

-- Samples -----------------------------------------------------------------------

-- | Compare (or, with FIGMENT_UPDATE_DOCS=1, rewrite) a sample file.
sample :: FilePath -> FilePath -> Text -> Assertion
sample root name actual = do
    let path = root </> "docs" </> "examples" </> name
    update <- regenerate
    if update
        then TIO.writeFile path (Text.stripEnd actual <> "\n")
        else do
            expected <- TIO.readFile path
            when (Text.stripEnd expected /= Text.stripEnd actual) $
                assertFailure
                    ( "docs/examples/"
                        <> name
                        <> " is out of date. It should be:\n\n"
                        <> Text.unpack actual
                        <> "\nRegenerate with: FIGMENT_UPDATE_DOCS=1 cabal test -f dev, then python3 scripts/sync-docs.py"
                    )

samples :: FilePath -> [TestTree]
samples root =
    [ testCase "the error report for broken.toml" $ do
        toml <- TIO.readFile (root </> "docs" </> "examples" </> "broken.toml")
        out <- report toml
        sample root "errors.txt" out
    , testCase "where each setting came from" $ do
        toml <- TIO.readFile (root </> "docs" </> "examples" </> "service.toml")
        let vars = Env.fromList [("APP_PORT", "9000"), ("APP_DB__POOL", "20")] (Env.split "__" (F.prefixed "APP_"))
            fig = F.from (F.fromText F.toml toml) & F.merge vars
        out <- explain fig
        sample root "sources.txt" out
    , testCase "the settings reference" $
        sample root "settings-reference.md" (Schema.renderMarkdown settingsSchema)
    ]

-- Running the examples ------------------------------------------------------------

examples :: FilePath -> [TestTree]
examples root =
    [ testCase "quick start" $ Jail.withJail $ \j -> do
        _ <- Jail.createFile j "App.toml" "name = \"demo\"\n"
        Jail.setEnv j "APP_DEBUG" "true"
        cfg <- F.loadExtractOrThrow QuickStart.figment
        (QuickStart.name cfg, QuickStart.port cfg, QuickStart.debug cfg) @?= ("demo", 8080, True)
    , testCase "the reload example compiles" $ seq Runtime.demo (pure ())
    , testCase "partial configurations" $ do
        l <- F.load (F.from (Env.fromList [("SRV_HOST", "0.0.0.0")] (F.prefixed "SRV_"))) >>= either (assertFailure . Text.unpack . F.renderErrors) pure
        fmap Partial.host (Partial.missing l) @?= Right "0.0.0.0"
    , testCase "the schema example" $ do
        let md = Schema.renderMarkdown DocSchema.appSchema
        assertBool "documented key" ("TCP port to listen on" `Text.isInfixOf` md)
    , testCase "tutorial: a file" $ do
        toml <- TIO.readFile (root </> "docs" </> "examples" </> "service.toml")
        Jail.withJail $ \j -> do
            _ <- Jail.createFile j "service.toml" toml
            s <- loadSettings fromFile
            (host s, port s, level s) @?= ("127.0.0.1", 8080, Info)
    , testCase "tutorial: layering" overridesWork
    , testCase "tutorial: layering without global state" pureEnvironment
    , testCase "tutorial: layers beat the file, the command line beats the environment" $ do
        toml <- TIO.readFile (root </> "docs" </> "examples" </> "service.toml")
        Jail.withJail $ \j -> do
            _ <- Jail.createFile j "service.toml" toml
            Jail.setEnv j "APP_PORT" "9000"
            Jail.setEnv j "APP_DB__POOL" "20"
            s <- loadSettings (layered ["--port=9100"])
            (port s, pool (db s)) @?= (9100, 20)
    , testCase "tutorial: profiles" $ do
        toml <- TIO.readFile (root </> "docs" </> "examples" </> "profiles.toml")
        Jail.withJail $ \j -> do
            _ <- Jail.createFile j "profiles.toml" toml
            dev <- loadSettings (profiled F.Default)
            prod <- loadSettings (profiled "production")
            (port dev, level dev, pool (db dev)) @?= (8080, Debug, 5)
            (port prod, level prod, pool (db prod), url (db prod)) @?= (80, Warn, 50, "postgres://localhost/app")
            Jail.setEnv j "APP_PROFILE" "production"
            p <- chooseProfile
            p @?= "production"
    , testCase "tutorial: secrets from a directory" $ do
        toml <- TIO.readFile (root </> "docs" </> "examples" </> "service.toml")
        Jail.withJail $ \j -> do
            _ <- Jail.createFile j "service.toml" toml
            _ <- Jail.createFile j "secrets/token" "from-the-secret-volume\n"
            _ <- Jail.createFile j "secrets/db__url" "postgres://secret-host/app"
            s <- loadSettings (withSecrets "secrets" fromFile)
            F.revealSecret (token s) @?= "from-the-secret-volume"
            url (db s) @?= "postgres://secret-host/app"
            assertBool "the secret is redacted by show" (not ("from-the-secret-volume" `Text.isInfixOf` Text.pack (show s)))
    , testCase "tutorial: reload" $ do
        toml <- TIO.readFile (root </> "docs" </> "examples" </> "service.toml")
        Jail.withJail $ \j -> do
            path <- Jail.createFile j "service.toml" toml
            rt <- startSettings (F.from (F.fileExact F.toml path))
            TIO.writeFile path (Text.replace "port = 8080" "port = 9090" toml)
            msg <- refresh rt
            assertBool (Text.unpack msg) ("version 2" `Text.isInfixOf` msg)
            now <- RT.snapshot rt
            port (RT.snapshotValue now) @?= 9090
            TIO.writeFile path "port = "
            bad <- refresh rt
            assertBool (Text.unpack bad) ("keeping the previous configuration" `Text.isInfixOf` bad)
            kept <- RT.snapshot rt
            port (RT.snapshotValue kept) @?= 9090
    , testCase "cookbook: Kubernetes" $ do
        toml <- TIO.readFile (root </> "docs" </> "examples" </> "service.toml")
        Jail.withJail $ \j -> do
            _ <- Jail.createFile j "etc/config.toml" toml
            _ <- Jail.createFile j "secrets/token" "k8s-token\n"
            Jail.setEnv j "APP_PORT" "9000"
            s <- loadSettings (kubernetes "etc" "secrets")
            (port s, F.revealSecret (token s)) @?= (9000, "k8s-token")
    , testCase "cookbook: Docker secrets are optional" $ do
        r <- F.load dockerSecrets
        either (assertFailure . Text.unpack . F.renderErrors) (const (pure ())) r
    , testCase "cookbook: systemd credentials" $ Jail.withJail $ \j -> do
        _ <- Jail.createFile j "creds/token" "from-systemd"
        Jail.setEnv j "CREDENTIALS_DIRECTORY" "creds"
        fig <- systemd
        l <- F.load fig >>= either (assertFailure . Text.unpack . F.renderErrors) pure
        F.extractAt (F.keyPath "token") l @?= Right ("from-systemd" :: Text)
    , testCase "cookbook: a library publishes defaults" $ Jail.withJail $ \j -> do
        _ <- Jail.createFile j "MyApp.toml" "workers = 16\n"
        l <- F.load (libraryFigment <> applicationFigment) >>= either (assertFailure . Text.unpack . F.renderErrors) pure
        F.extractAt (F.keyPath "workers") l @?= Right (16 :: Int)
    , testCase "troubleshooting: strict decoding and extractLossy" $ do
        let fig = F.from (F.fromText F.toml "host = \"h\"\nport = \"8080\"\nlevel = \"info\"\ntoken = \"t\"\n[db]\nurl = \"u\"\npool = \"3\"\n")
        strict <- F.loadExtract @Settings fig
        either (const (pure ())) (const (assertFailure "a string is not a number")) strict
        loose <- lenient fig
        fmap port loose @?= Right 8080
    ]
