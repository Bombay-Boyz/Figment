{-# LANGUAGE CPP #-}

{- | The directory provider: Kubernetes ConfigMap and Secret volumes,
Docker and systemd secrets.
-}
module Figment.Test.Directory (tests) where

import Control.Monad (forM_)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.HUnit
#if !defined(mingw32_HOST_OS)
import System.Directory (createDirectoryLink, createFileLink)
import System.Posix.Files (createNamedPipe, ownerReadMode, ownerWriteMode, unionFileModes)
#endif

import Figment
import Figment.Jail (Jail)
import Figment.Jail qualified as Jail
import Figment.Metadata (interpolate)
import Figment.Provider.Conformance
import Figment.Provider.Directory qualified as Dir

tests :: TestTree
tests =
    testGroup
        "Directory provider"
        ( [ conformanceTests suite
          , testGroup "behaviour" behaviour
          ]
            ++ [testGroup "symbolic links and special files" links | not windows]
        )

#if defined(mingw32_HOST_OS)
windows :: Bool
windows = True
#else
windows :: Bool
windows = False
#endif

limits :: Int -> Int -> Limits
limits d n = either (error . show) id (mkLimits d n)

-- | A fresh jail holding a populated @cfg@ directory.
fixture :: [(FilePath, Text)] -> Setup Dir.Directory
fixture files = Setup $ \act -> Jail.withJail $ \j -> do
    forM_ files $ \(name, body) -> Jail.createFile j ("cfg" </> name) body
    _ <- Jail.createDirectory j "cfg"
    act (Dir.directory (Jail.jailDirectory j </> "cfg"))

suite :: Conformance Dir.Directory
suite =
    (conformance "directory")
        { cfValid =
            [ Case
                "files, nested directories and a separator"
                (withSplit (fixture [("port", "8080\n"), ("db__host", "h\n"), ("db__pool", "[1, 2]"), ("tls/cert", "PEM\n"), ("name", "007")]))
                ( Just
                    ( Aeson.object
                        [ "port" .= (8080 :: Int)
                        , "db" .= Aeson.object ["host" .= ("h" :: Text), "pool" .= [1 :: Int, 2]]
                        , "tls" .= Aeson.object ["cert" .= ("PEM" :: Text)]
                        , "name" .= (7 :: Int)
                        ]
                    )
                )
            , Case "an empty directory" (fixture []) (Just (Aeson.object []))
            ]
        , cfInvalid =
            [
                ( "contents that are not UTF-8"
                , Setup $ \act -> Jail.withJail $ \j -> do
                    _ <- Jail.createBinaryFile j "cfg/key" (BC.pack "ab\xff\xfe")
                    act (Dir.directory (Jail.jailDirectory j </> "cfg"))
                )
            , ("a name and a key below it", withSplit (fixture [("a", "1"), ("a__b", "2")]))
            , ("an empty key segment", withSplit (fixture [("a____b", "1")]))
            ,
                ( "a required directory that is missing"
                , Setup $ \act -> Jail.withJail $ \j ->
                    act (Dir.required (Dir.directory (Jail.jailDirectory j </> "absent")))
                )
            ,
                ( "a file where a directory is expected"
                , Setup $ \act -> Jail.withJail $ \j -> do
                    path <- Jail.createFile j "plain" "x"
                    act (Dir.directory path)
                )
            ]
        , cfOversized =
            [ ("too many files", limits 64 100, fixture [("k" ++ show i, "1") | i <- [1 .. 1000 :: Int]])
            , ("too many bytes", either (error . show) id (withMaxBytes 10 defaultLimits), fixture [("a", "123456"), ("b", "123456")])
            , ("nested too deeply", limits 10 100000, fixture [(foldr1 (</>) (replicate 20 "d") </> "k", "1")])
            , ("a key nested too deeply by its name", limits 10 100000, withSplit (fixture [(Text.unpack (Text.intercalate "__" (replicate 50 "k")), "1")]))
            ]
        }

withSplit :: Setup Dir.Directory -> Setup Dir.Directory
withSplit (Setup f) = Setup $ \act -> f (act . Dir.split "__")

okLoad :: Dir.Directory -> IO Loaded
okLoad d = load (from d) >>= either (assertFailure . Text.unpack . renderErrors) pure

errLoad :: Dir.Directory -> IO ConfigErrors
errLoad d = load (from d) >>= either pure (const (assertFailure "expected an error"))

at :: Text -> Loaded -> Maybe Node
at k l = valueNode <$> findValue (keyPath k) l

withDir :: [(FilePath, Text)] -> (Jail -> FilePath -> IO a) -> IO a
withDir files act = Jail.withJail $ \j -> do
    forM_ files $ \(name, body) -> Jail.createFile j ("cfg" </> name) body
    _ <- Jail.createDirectory j "cfg"
    act j (Jail.jailDirectory j </> "cfg")

behaviour :: [TestTree]
behaviour =
    [ testCase "the file name is the key and the contents the value; one trailing newline goes" $
        withDir [("host", "example.org\n"), ("port", "8080\r\n"), ("blank", "x\n\n")] $ \_ p -> do
            l <- okLoad (Dir.directory p)
            at "host" l @?= Just (String "example.org")
            at "port" l @?= Just (Num (Finite 8080))
            at "blank" l @?= Just (String "x\n")
    , testCase "keepTrailingNewline keeps it" $
        withDir [("host", "example.org\n")] $ \_ p -> do
            l <- okLoad (Dir.keepTrailingNewline (Dir.directory p))
            at "host" l @?= Just (String "example.org\n")
    , testCase "unparsed keeps every value a string" $
        withDir [("port", "8080"), ("flag", "true")] $ \_ p -> do
            l <- okLoad (Dir.unparsed (Dir.directory p))
            at "port" l @?= Just (String "8080")
            at "flag" l @?= Just (String "true")
    , testCase "a number-like value still reaches a Text field verbatim" $
        withDir [("zip", "007\n")] $ \_ p -> do
            l <- okLoad (Dir.directory p)
            (extract l :: Either ConfigErrors (Map.Map Text Text)) @?= Right (Map.fromList [("zip", "007")])
    , testCase "names that start with a dot are ignored" $
        withDir [(".hidden", "x"), ("..data_not_a_link", "y"), ("shown", "z")] $ \_ p -> do
            l <- okLoad (Dir.directory p)
            at ".hidden" l @?= Nothing
            at "shown" l @?= Just (String "z")
    , testCase "a missing directory contributes nothing; required makes it an error" $
        Jail.withJail $ \j -> do
            let p = Jail.jailDirectory j </> "absent"
            l <- okLoad (Dir.directory p)
            (extract l :: Either ConfigErrors (Map.Map Text Text)) @?= Right Map.empty
            es <- errLoad (Dir.required (Dir.directory p))
            assertBool (Text.unpack (renderErrors es)) ("absent" `Text.isInfixOf` renderErrors es)
    , testCase "values are tagged with the directory, and keys render as file names" $
        withDir [("db__url", "x")] $ \_ p -> do
            l <- okLoad (Dir.split "__" (Dir.directory p))
            case findMetadata (keyPath "db.url") l of
                Nothing -> assertFailure "the value has no metadata"
                Just m -> do
                    metaName m @?= "directory"
                    metaSource m @?= Just (FileSource p)
                    interpolate m Default (keyPath "db.url") @?= Text.pack (p ++ "/db__url")
    , testCase "errors name the key and never echo the contents" $
        Jail.withJail $ \j -> do
            _ <- Jail.createBinaryFile j "cfg/token" (BC.pack "SECRETBYTES\xff")
            es <- errLoad (Dir.directory (Jail.jailDirectory j </> "cfg"))
            let msg = renderErrors es
            assertBool (Text.unpack msg) ("token" `Text.isInfixOf` msg)
            assertBool "must not echo the contents" (not ("SECRETBYTES" `Text.isInfixOf` msg))
    , testCase "a profile can be chosen" $
        withDir [("k", "v")] $ \_ p -> do
            l <- okLoad (Dir.inProfile "prod" (Dir.directory p))
            profiles l @?= ["prod"]
    ]

links :: [TestTree]
#if defined(mingw32_HOST_OS)
links = []
#else
links =
  [ testCase "Kubernetes' layout (key -> ..data/key, ..data -> ..timestamp) is read" $
      Jail.withJail $ \j -> do
        _ <- Jail.createFile j "cfg/..2026_01_01/port" "8080\n"
        _ <- Jail.createFile j "cfg/..2026_01_01/db__url" "postgres://db/app\n"
        createDirectoryLink "..2026_01_01" (Jail.jailDirectory j </> "cfg" </> "..data")
        createFileLink ("..data" </> "port") (Jail.jailDirectory j </> "cfg" </> "port")
        createFileLink ("..data" </> "db__url") (Jail.jailDirectory j </> "cfg" </> "db__url")
        l <- okLoad (Dir.split "__" (Dir.directory (Jail.jailDirectory j </> "cfg")))
        at "port" l @?= Just (Num (Finite 8080))
        at "db.url" l @?= Just (String "postgres://db/app")
        -- only the two published keys: the timestamp directory is not read twice
        fmap (const ()) (at "..2026_01_01" l) @?= Nothing
  , testCase "the mount point itself may be a link" $
      Jail.withJail $ \j -> do
        _ <- Jail.createFile j "real/k" "v"
        createDirectoryLink "real" (Jail.jailDirectory j </> "mount")
        l <- okLoad (Dir.directory (Jail.jailDirectory j </> "mount"))
        at "k" l @?= Just (String "v")
  , testCase "a link that leads outside the directory is reported, not read" $
      Jail.withJail $ \j -> do
        _ <- Jail.createFile j "elsewhere/passwd" "root:x:0:0\n"
        _ <- Jail.createDirectory j "cfg"
        createFileLink (".." </> "elsewhere" </> "passwd") (Jail.jailDirectory j </> "cfg" </> "key")
        es <- errLoad (Dir.directory (Jail.jailDirectory j </> "cfg"))
        let msg = renderErrors es
        assertBool (Text.unpack msg) ("outside the directory" `Text.isInfixOf` msg)
        assertBool "must not read it" (not ("root" `Text.isInfixOf` msg))
  , testCase "a directory link that leads back into itself is a cycle, not a hang" $
      Jail.withJail $ \j -> do
        _ <- Jail.createFile j "cfg/k" "v"
        createDirectoryLink "." (Jail.jailDirectory j </> "cfg" </> "again")
        es <- errLoad (Dir.directory (Jail.jailDirectory j </> "cfg"))
        assertBool (Text.unpack (renderErrors es)) ("cycle" `Text.isInfixOf` renderErrors es)
  , testCase "a link that leads nowhere is reported" $
      Jail.withJail $ \j -> do
        _ <- Jail.createDirectory j "cfg"
        createFileLink "absent" (Jail.jailDirectory j </> "cfg" </> "key")
        es <- errLoad (Dir.directory (Jail.jailDirectory j </> "cfg"))
        assertBool (Text.unpack (renderErrors es)) ("key" `Text.isInfixOf` renderErrors es)
  , testCase "a named pipe is refused instead of blocking" $
      Jail.withJail $ \j -> do
        _ <- Jail.createDirectory j "cfg"
        createNamedPipe (Jail.jailDirectory j </> "cfg" </> "pipe") (unionFileModes ownerReadMode ownerWriteMode)
        es <- errLoad (Dir.directory (Jail.jailDirectory j </> "cfg"))
        assertBool (Text.unpack (renderErrors es)) ("named pipe" `Text.isInfixOf` renderErrors es)
  ]
#endif
