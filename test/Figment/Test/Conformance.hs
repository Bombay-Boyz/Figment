-- | Every built-in provider, run through the provider conformance suite.
module Figment.Test.Conformance (tests) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Data.Text qualified as Text
import Test.Tasty

import Figment
import Figment.Provider.Conformance
import Figment.Provider.Env qualified as Env

tests :: TestTree
tests =
    testGroup
        "Provider conformance"
        [ conformanceTests jsonSuite
        , conformanceTests tomlSuite
        , conformanceTests yamlSuite
        , conformanceTests envSuite
        , conformanceTests cliSuite
        , conformanceTests serializedSuite
        ]

limits :: Int -> Int -> Limits
limits d n = either (error . show) id (mkLimits d n)

brackets :: Int -> Text -> Text -> Text
brackets n open close = Text.replicate n open <> Text.replicate n close

wide :: Int -> Text
wide n = Text.intercalate "," (replicate n "1")

sample :: Aeson.Value
sample =
    Aeson.object
        [ "name" .= ("app" :: Text)
        , "port" .= (8080 :: Int)
        , "tags" .= [Aeson.String "a", Aeson.String "b"]
        , "db" .= Aeson.object ["host" .= ("h" :: Text), "pool" .= [Aeson.object ["n" .= (1 :: Int)]]]
        , "off" .= False
        , "none" .= Aeson.Null
        ]

sampleNoNull :: Aeson.Value
sampleNoNull =
    Aeson.object
        [ "name" .= ("app" :: Text)
        , "port" .= (8080 :: Int)
        , "tags" .= [Aeson.String "a", Aeson.String "b"]
        , "db" .= Aeson.object ["host" .= ("h" :: Text), "pool" .= [Aeson.object ["n" .= (1 :: Int)]]]
        , "off" .= False
        ]

jsonSuite :: Conformance Data
jsonSuite =
    (conformance "JSON")
        { cfValid =
            [ valid "a document with every kind of value" (fromText json "{\"name\":\"app\",\"port\":8080,\"tags\":[\"a\",\"b\"],\"db\":{\"host\":\"h\",\"pool\":[{\"n\":1}]},\"off\":false,\"none\":null}") (Just sample)
            , valid "the empty document" (fromText json "{}") (Just (Aeson.object []))
            , valid "a byte-order mark" (fromText json "\xFEFF{\"a\":1}") (Just (Aeson.object ["a" .= (1 :: Int)]))
            ]
        , cfInvalid =
            [ invalid "truncated" (fromText json "{\"a\":")
            , invalid "not a dictionary" (fromText json "[1,2]")
            , invalid "a duplicate key" (fromText json "{\"a\":1,\"a\":2}")
            , invalid "trailing characters" (fromText json "{} x")
            ]
        , cfOversized =
            [ oversized "nested too deeply" (limits 10 100000) (fromText json ("{\"a\":" <> brackets 100 "[" "]" <> "}"))
            , oversized "too many values" (limits 64 100) (fromText json ("{\"a\":[" <> wide 1000 <> "]}"))
            , oversized "too many bytes" (withLimitBytes 10) (fromText json "{\"abc\":\"defghijklmnop\"}")
            ]
        }

withLimitBytes :: Int -> Limits
withLimitBytes n = either (error . show) id (withMaxBytes n defaultLimits)

tomlSuite :: Conformance Data
tomlSuite =
    (conformance "TOML")
        { cfValid =
            [ valid "tables, arrays and scalars" (fromText toml "name = \"app\"\nport = 8080\ntags = [\"a\", \"b\"]\noff = false\n[db]\nhost = \"h\"\n[[db.pool]]\nn = 1\n") (Just sampleNoNull)
            , valid "the empty document" (fromText toml "") (Just (Aeson.object []))
            ]
        , cfInvalid =
            [ invalid "a syntax error" (fromText toml "a = ")
            , invalid "a duplicate key" (fromText toml "a = 1\na = 2\n")
            , invalid "an unterminated string" (fromText toml "a = \"abc")
            ]
        , cfOversized =
            [ oversized "nested too deeply" (limits 10 100000) (fromText toml ("a = " <> brackets 100 "[" "]"))
            , oversized "too many values" (limits 64 100) (fromText toml ("a = [" <> wide 1000 <> "]"))
            , oversized "too many bytes" (withLimitBytes 10) (fromText toml "abc = \"defghijklmnop\"\n")
            ]
        }

yamlSuite :: Conformance Data
yamlSuite =
    (conformance "YAML")
        { cfValid =
            [ valid "mappings, sequences and scalars" (fromText yaml "name: app\nport: 8080\ntags: [a, b]\ndb:\n  host: h\n  pool:\n    - n: 1\noff: false\nnone: null\n") (Just sample)
            , valid "anchors and aliases" (fromText yaml "base: &b {x: 1}\ncopy: *b\n") (Just (Aeson.object ["base" .= Aeson.object ["x" .= (1 :: Int)], "copy" .= Aeson.object ["x" .= (1 :: Int)]]))
            ]
        , cfInvalid =
            [ invalid "a syntax error" (fromText yaml "a: [1, 2\n")
            , invalid "not a mapping" (fromText yaml "- 1\n- 2\n")
            , invalid "a duplicate key" (fromText yaml "a: 1\na: 2\n")
            ]
        , cfOversized =
            [ oversized "nested too deeply" (limits 10 100000) (fromText yaml ("a: " <> brackets 100 "[" "]"))
            , oversized "too many values" (limits 64 100) (fromText yaml ("a: [" <> wide 1000 <> "]"))
            , oversized "an alias bomb" (limits 64 1000) (fromText yaml aliasBomb)
            , oversized "too many bytes" (withLimitBytes 10) (fromText yaml "abc: defghijklmnop\n")
            ]
        }

aliasBomb :: Text
aliasBomb =
    Text.unlines
        ( ["a: &a [1,1,1,1,1,1,1,1,1,1]"]
            ++ [ Text.pack [c1] <> ": &" <> Text.pack [c1] <> " [" <> Text.intercalate "," (replicate 10 ("*" <> Text.pack [c0])) <> "]"
               | (c0, c1) <- zip "abcdef" "bcdefg"
               ]
        )

envSuite :: Conformance Env.Env
envSuite =
    (conformance "environment variables")
        { cfValid =
            [ valid
                "prefixed, split and parsed"
                (Env.fromList [("APP_PORT", "8080"), ("APP_DB__HOST", "h"), ("APP_TAGS", "[a, b]"), ("OTHER", "x")] (Env.split "__" (Env.prefixed "APP_")))
                (Just (Aeson.object ["port" .= (8080 :: Int), "db" .= Aeson.object ["host" .= ("h" :: Text)], "tags" .= [Aeson.String "a", Aeson.String "b"]]))
            , valid "no variables" (Env.fromList [] (Env.prefixed "APP_")) (Just (Aeson.object []))
            ]
        , cfInvalid =
            [ invalid "a value and a table at one key" (Env.fromList [("APP_DB", "x"), ("APP_DB.HOST", "y")] (Env.prefixed "APP_"))
            , invalid "two names equal after lower-casing" (Env.fromList [("APP_A", "1"), ("app_a", "2")] (Env.prefixed "APP_"))
            ]
        , cfOversized =
            [ oversized "a value nested too deeply" (limits 10 100000) (Env.fromList [("APP_A", brackets 100 "[" "]")] (Env.prefixed "APP_"))
            , oversized "a value with too many elements" (limits 64 100) (Env.fromList [("APP_A", "[" <> wide 1000 <> "]")] (Env.prefixed "APP_"))
            , oversized "a key nested too deeply" (limits 10 100000) (Env.fromList [("APP_" <> Text.intercalate "." (replicate 100 "k"), "1")] (Env.prefixed "APP_"))
            , oversized "too many variables" (limits 64 100) (Env.fromList [("APP_K" <> Text.pack (show i), "1") | i <- [1 .. 1000 :: Int]] (Env.prefixed "APP_"))
            ]
        }

cliSuite :: Conformance Cli
cliSuite =
    (conformance "command-line arguments")
        { cfValid =
            [ valid
                "options and nested keys"
                (cli ["--port=8080", "--db.host=h", "--tags=[a, b]"])
                (Just (Aeson.object ["port" .= (8080 :: Int), "db" .= Aeson.object ["host" .= ("h" :: Text)], "tags" .= [Aeson.String "a", Aeson.String "b"]]))
            , valid "no arguments" (cli []) (Just (Aeson.object []))
            ]
        , cfInvalid =
            [ invalid "a value and a table at one key" (cli ["--db=1", "--db.host=2"])
            ]
        , cfOversized =
            [ oversized "a value nested too deeply" (limits 10 100000) (cli ["--a=" <> brackets 100 "[" "]"])
            , oversized "a value with too many elements" (limits 64 100) (cli ["--a=[" <> wide 1000 <> "]"])
            , oversized "a key nested too deeply" (limits 10 100000) (cli ["--" <> Text.intercalate "." (replicate 100 "k") <> "=1"])
            , oversized "too many arguments" (limits 64 100) (cli ["--k" <> Text.pack (show i) <> "=1" | i <- [1 .. 1000 :: Int]])
            ]
        }

serializedSuite :: Conformance Serialized
serializedSuite =
    (conformance "serialized Haskell values")
        { cfValid =
            [ valid "an object" (defaults sample) (Just sample)
            ]
        , cfInvalid =
            [ invalid "a value that is not an object" (defaults (1 :: Int))
            ]
        , cfOversized =
            [ oversized "nested too deeply" (limits 10 100000) (defaults (deep 100))
            , oversized "too many values" (limits 64 100) (defaults (Aeson.object ["a" .= replicate 1000 (1 :: Int)]))
            ]
        }

deep :: Int -> Aeson.Value
deep 0 = Aeson.Number 1
deep n = Aeson.object ["a" .= deep (n - 1)]
