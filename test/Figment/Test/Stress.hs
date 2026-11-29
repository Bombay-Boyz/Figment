{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Stress, fuzz and differential tests.

* Whatever bytes a provider is given, it returns a value or an error:
  it never throws, never hangs, and never exceeds the limits.
* JSON is compared against aeson, and TOML and YAML against JSON and a
  reference writer, on thousands of generated documents (the number of
  cases is raised in CI).
* Paths round-trip, durations parse exactly, and named pipes are refused.
-}
module Figment.Test.Stress (tests) where

import Control.DeepSeq (force)
import Control.Exception (SomeException, evaluate, try)
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.Char (chr, ord)
import Data.Map.Strict qualified as Map
import Data.Scientific (Scientific, scientific)
import Data.Scientific qualified as Sci
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime)
import Data.Vector qualified as Vector
import System.Timeout (timeout)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (QuickCheckTests (..), testProperty)

import Figment
import Figment.Aeson (fromAeson, toAeson)
import Figment.Jail qualified as Jail
import Figment.Path (fromSegments)
import Figment.Provider.Cli qualified as Cli
import Figment.Provider.Env qualified as Env
import Figment.Value qualified as V

#if !defined(mingw32_HOST_OS)
import System.Posix.Files (createNamedPipe, ownerReadMode, ownerWriteMode, unionFileModes)
#endif

tests :: TestTree
tests =
    adjustOption (\(QuickCheckTests n) -> QuickCheckTests (max 300 n)) $
        testGroup
            "stress"
            [ testGroup "never throws, never hangs, never exceeds the limits" robustness
            , testGroup "differential" differential
            , testGroup "paths" paths
            , testGroup "durations" durations
            , testGroup "enum keys" enumKeys
            , testGroup "named pipes" pipes
            ]

------------------------------------------------------------------------
-- Generators

genChar :: Gen Char
genChar =
    frequency
        [ (10, choose ('a', 'z'))
        , (3, choose ('0', '9'))
        , (3, elements "\"\\/ .[]{}=,:#-_'\t\n\r")
        , (2, chr <$> choose (0, 31))
        , (1, pure '\DEL')
        , (2, chr <$> choose (0x80, 0xD7FF))
        , (1, chr <$> choose (0xE000, 0xFFFD))
        , (1, chr <$> choose (0x10000, 0x10FFFF))
        , (1, elements "\x202e\x200b\xfeff\x301")
        ]

genText :: Gen Text
genText = Text.pack <$> (chooseInt (0, 12) >>= \n -> vectorOf n genChar)

genNumber :: Gen Scientific
genNumber = do
    c <- choose (-1000000000000, 1000000000000 :: Integer)
    e <- chooseInt (-6, 3)
    pure (scientific c e)

-- | Values that every format can carry (no nulls: TOML has none).
genPlain :: Bool -> Int -> Gen Value
genPlain nulls d =
    frequency $
        [ (2, V.bool <$> arbitrary)
        , (3, V.number <$> genNumber)
        , (3, V.string <$> genText)
        ]
            ++ [(1, pure V.null) | nulls]
            ++ [ (2, V.array <$> (chooseInt (0, 4) >>= \n -> vectorOf n (genPlain nulls (d - 1))))
               | d > 0
               ]
            ++ [ (3, V.dict <$> (chooseInt (0, 4) >>= \n -> vectorOf n ((,) <$> genText <*> genPlain nulls (d - 1))))
               | d > 0
               ]

genRoot :: Bool -> Gen Value
genRoot nulls = V.dict <$> (chooseInt (0, 5) >>= \n -> vectorOf n ((,) <$> genText <*> genPlain nulls 3))

-- | Text built from the characters that make parsers misbehave.
genHostile :: Gen Text
genHostile = Text.pack <$> (chooseInt (0, 400) >>= \n -> vectorOf n c)
  where
    c = frequency [(8, elements "[]{}=,.:\"'\\#-+_ \n\t0123456789aeE!&*|>%@`~"), (2, genChar), (1, pure '\0')]

------------------------------------------------------------------------
-- Measuring a value

nodes :: Value -> Int
nodes (Value _ n) = case n of
    Array xs -> 1 + sum (fmap nodes xs)
    Dict m -> 1 + sum (fmap nodes (Map.elems m))
    _ -> 1

depth :: Value -> Int
depth (Value _ n) = case n of
    Array xs -> 1 + maximum (0 : map depth (Vector.toList xs))
    Dict m -> 1 + maximum (0 : map depth (Map.elems m))
    _ -> 1

------------------------------------------------------------------------
-- Robustness

-- | Run an action with a time limit; 'Nothing' is a hang, 'Left' a throw.
guarded :: IO a -> IO (Maybe (Either SomeException a))
guarded = timeout 20000000 . try

robustness :: [TestTree]
robustness =
    [ testProperty ("hostile text, " ++ name ++ ", is a value or an error, within the limits") $
        forAll genHostile $ \t -> ioProperty $ do
            let lim = either (error "limits") id (mkLimits 16 200)
            r <- guarded $ do
                l <- load (withLimits lim (from (fromText fmt t)))
                evaluate (force (either (const (0, 0)) (\x -> (nodes (selected x), depth (selected x))) l))
            pure $ case r of
                Nothing -> counterexample "timed out" False
                Just (Left e) -> counterexample ("threw: " ++ show e) False
                Just (Right (n, d)) -> counterexample (show (n, d)) (n <= 200 + 1 && d <= 16 + 1)
    | (name, fmt) <- [("JSON", json), ("TOML", toml), ("YAML", yaml)]
    ]
        ++ [ testProperty "hostile environment values never throw and respect the limits" $
                forAll genHostile $ \t -> ioProperty $ do
                    let lim = either (error "limits") id (mkLimits 16 200)
                    r <- guarded $ do
                        l <- load (withLimits lim (from (Env.fromList [("APP_X", t)] (Env.prefixed "APP_"))))
                        evaluate (force (either (const 0) (nodes . selected) l))
                    pure $ case r of
                        Nothing -> counterexample "timed out" False
                        Just (Left e) -> counterexample ("threw: " ++ show e) False
                        Just (Right n) -> counterexample (show n) (n <= 201)
           , testProperty "hostile command-line arguments never throw" $
                forAll genHostile $ \t -> ioProperty $ do
                    r <- guarded $ do
                        l <- load (from (Cli.cli ["--x=" <> t, "--" <> Text.take 6 t]))
                        evaluate (force (either (const 0) (nodes . selected) l))
                    pure $ case r of
                        Nothing -> counterexample "timed out" False
                        Just (Left e) -> counterexample ("threw: " ++ show e) False
                        Just (Right _) -> property True
           , testCase "a deeply nested hostile document is rejected quickly in every format" $ do
                let n = 200000
                    docs =
                        [ ("JSON", json, Text.replicate n "[" <> Text.replicate n "]")
                        , ("YAML", yaml, Text.replicate n "[" <> Text.replicate n "]")
                        , ("TOML", toml, "a = " <> Text.replicate n "[" <> Text.replicate n "]")
                        ]
                mapM_
                    ( \(name, fmt, t) -> do
                        r <- guarded (load (from (fromText fmt t)) >>= evaluate . either (const False) (const True))
                        case r of
                            Just (Right False) -> pure ()
                            other -> assertFailure (name ++ ": " ++ show (fmap (fmap show) other))
                    )
                    docs
           ]

------------------------------------------------------------------------
-- Differential

loadData :: Format -> Text -> IO (Either ConfigErrors Value)
loadData fmt t = fmap selected <$> load (from (fromText fmt t))

jsonText :: Value -> Text
jsonText = TE.decodeUtf8 . LBS.toStrict . Aeson.encode . toAeson

differential :: [TestTree]
differential =
    [ testProperty "JSON: Figment reads what aeson writes, exactly" $
        forAll (genRoot True) $ \v -> ioProperty $ do
            r <- loadData json (jsonText v)
            pure $ case r of
                Left es -> counterexample (show es) False
                Right got -> counterexample (show got) (V.stripTags got === V.stripTags v)
    , testProperty "JSON: on damaged documents Figment and aeson agree" $
        forAllShow ((,) <$> genRoot True <*> genDamage) (show . fst) $ \(v, dmg) -> ioProperty $ do
            let t = dmg (jsonText v)
                a = Aeson.eitherDecodeStrict (TE.encodeUtf8 t) :: Either String Aeson.Value
            r <- loadData json t
            pure $ case (a, r) of
                (Left _, Left _) -> property True
                (Right av, Right got) ->
                    case fromAeson (either (error "limits") id (mkLimits 64 100000)) av of
                        Right want -> counterexample (Text.unpack t) (V.stripTags got === V.stripTags want)
                        Left _ -> property True
                (Right _, Left es)
                    | any isDuplicate (errorList es) -> property True -- deliberately stricter than aeson, which keeps the last
                    | otherwise -> counterexample ("Figment rejects what aeson accepts: " ++ Text.unpack t ++ "\n" ++ show es) False
                (Left e, Right _) -> counterexample ("Figment accepts what aeson rejects: " ++ Text.unpack t ++ "\n" ++ e) False
    , testProperty "YAML: reads the JSON subset like JSON does" $
        forAll (yamlSafe <$> genRoot True) $ \v -> ioProperty $ do
            let t = jsonText v
            a <- loadData json t
            b <- loadData yaml t
            pure $ case (a, b) of
                (Right x, Right y) -> counterexample (Text.unpack t) (V.stripTags x === V.stripTags y)
                _ -> counterexample (Text.unpack t ++ "\n" ++ show (either show (const "ok") a, either show (const "ok") b)) False
    , testProperty "TOML: reads what a reference writer writes, exactly" $
        forAll (genRoot False) $ \v -> ioProperty $ do
            let t = tomlText v
            r <- loadData toml t
            pure $ case r of
                Left es -> counterexample (Text.unpack t ++ "\n" ++ show es) False
                Right got -> counterexample (Text.unpack t) (V.stripTags got === V.stripTags v)
    ]

{- | JSON may carry raw characters that YAML forbids (DEL and the C1
controls) or folds as line breaks (U+0085, U+2028, U+2029). Those are
differences between the two specifications, not defects, so they are
replaced before comparing the two readers.
-}
yamlSafe :: Value -> Value
yamlSafe (Value t n) = Value t $ case n of
    String x -> String (clean x)
    Array xs -> Array (fmap yamlSafe xs)
    Dict m -> Dict (Map.fromList [(clean k, yamlSafe x) | (k, x) <- Map.toList m])
    other -> other
  where
    clean = Text.map (\c -> if (c >= '\x7f' && c <= '\x9f') || c == '\x2028' || c == '\x2029' then 'x' else c)

isDuplicate :: ConfigError -> Bool
isDuplicate e = case errorKind e of
    DuplicateKey _ -> True
    _ -> False

-- | A corruption of a document: delete, duplicate or insert one character.
genDamage :: Gen (Text -> Text)
genDamage = do
    k <- chooseInt (0, 10000)
    c <- elements "[]{}\",:\\ 0e-.tfn\n"
    op <- chooseInt (0, 3)
    pure $ \t ->
        let i = if Text.null t then 0 else k `mod` (Text.length t + 1)
            (a, b) = Text.splitAt i t
         in case op of
                0 -> a <> Text.drop 1 b
                1 -> a <> Text.take 1 b <> b
                2 -> a <> Text.singleton c <> b
                _ -> t

-- | A reference TOML writer: every key quoted, every table inline.
tomlText :: Value -> Text
tomlText (Value _ (Dict m)) = Text.unlines [quoted k <> " = " <> val x | (k, x) <- Map.toList m]
tomlText _ = ""

val :: Value -> Text
val (Value _ n) = case n of
    Null -> "\"\""
    Bool b -> if b then "true" else "false"
    Num (Finite s)
        | Sci.isInteger s -> Text.pack (Sci.formatScientific Sci.Fixed (Just 0) s)
        | otherwise -> Text.pack (Sci.formatScientific Sci.Fixed Nothing s)
    Num _ -> "0"
    String t -> quoted t
    Array xs -> "[" <> Text.intercalate ", " (map val (Vector.toList xs)) <> "]"
    Dict m -> "{" <> Text.intercalate ", " [quoted k <> " = " <> val x | (k, x) <- Map.toList m] <> "}"

quoted :: Text -> Text
quoted t = "\"" <> Text.concatMap esc t <> "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc c
        | ord c < 32 || ord c == 127 = Text.pack ("\\u" ++ pad (hex (ord c)))
        | otherwise = Text.singleton c
    hex 0 = ""
    hex n = hex (n `div` 16) ++ ["0123456789ABCDEF" !! (n `mod` 16)]
    pad s = replicate (4 - length s) '0' ++ s

------------------------------------------------------------------------
-- Paths

genSegment :: Gen Segment
genSegment = oneof [Key <$> genKeyText, Index <$> chooseInt (-3, 1000)]
  where
    genKeyText = Text.pack <$> (chooseInt (1, 6) >>= \n -> vectorOf n (frequency [(5, choose ('a', 'z')), (2, elements ".[]\\-0123456789 "), (1, genChar)]))

paths :: [TestTree]
paths =
    [ testProperty "parsePath . renderPath is the identity" $
        forAll (chooseInt (0, 5) >>= \n -> vectorOf n genSegment) $ \segs ->
            let p = fromSegments segs
             in counterexample (Text.unpack (renderPath p)) (parsePath (renderPath p) === Right p)
    ]

------------------------------------------------------------------------
-- Durations

durations :: [TestTree]
durations =
    [ testCase "units" $ do
        parseDuration "250ms" @?= Just 0.25
        parseDuration "30s" @?= Just 30
        parseDuration "5m" @?= Just 300
        parseDuration "2h" @?= Just 7200
        parseDuration "1d" @?= Just 86400
        parseDuration "1w" @?= Just 604800
        parseDuration "1.5h" @?= Just 5400
        parseDuration "1h30m" @?= Just 5400
        parseDuration " 1h 30m 15s " @?= Just 5415
        parseDuration "30" @?= Just 30
        parseDuration "5" @?= Just 5
        parseDuration "30S" @?= Just 30
    , testCase "rejections" $
        mapM_
            (\t -> assertEqual (Text.unpack t) Nothing (parseDuration t))
            ["", " ", "s", "-5s", "5x", "5mo", "1y", "1.s", ".5s", "1s 30", "1e3s", "99999999999999999s", "1h1h30", "\x661s"]
    , testProperty "text is never a crash or a hang, and a result is never negative" $
        forAll genHostile $ \t -> ioProperty $ do
            r <- guarded (evaluate (parseDuration t))
            pure $ case r of
                Nothing -> counterexample "timed out" False
                Just (Left e) -> counterexample (show e) False
                Just (Right Nothing) -> property True
                Just (Right (Just d)) -> property (d >= (0 :: NominalDiffTime))
    , testProperty "n units are n times the unit" $
        forAll ((,) <$> chooseInt (0, 100000) <*> elements [("ms", 0.001), ("s", 1), ("m", 60), ("h", 3600), ("d", 86400), ("w", 604800)]) $
            \(n, (u, k)) -> parseDuration (Text.pack (show n) <> u) === Just (fromIntegral n * k)
    , testCase "decodes from numbers and text, rejects the rest" $ do
        let dec :: Text -> IO (Either ConfigErrors NominalDiffTime)
            dec t = do
                l <- load (from (fromText json t)) >>= either (assertFailure . show) pure
                pure (extractAt (keyPath "d") l)
        dec "{\"d\": \"1m30s\"}" >>= (@?= Right 90) . id
        dec "{\"d\": 2.5}" >>= (@?= Right 2.5) . id
        dec "{\"d\": -1}" >>= \r -> assertBool "negative" (isLeft' r)
        dec "{\"d\": 1e9999999}" >>= \r -> assertBool "huge exponent" (isLeft' r)
        r <- timeout 10000000 (dec "{\"d\": 1e-9999999}")
        assertBool "tiny exponent finished" (maybe False (const True) r)
    ]
  where
    isLeft' = either (const True) (const False)

------------------------------------------------------------------------
-- Enum keys

data Colour = Red | Green | Blue
    deriving stock (Eq, Ord, Show, Bounded, Enum)

instance FromConfigKey Colour where fromConfigKey = enumKey

enumKeys :: [TestTree]
enumKeys =
    [ testCase "a Map of an enumeration decodes, case-insensitively" $ do
        l <- load (from (fromText json "{\"m\": {\"red\": 1, \"BLUE\": 2}}")) >>= either (assertFailure . show) pure
        extractAt (keyPath "m") l @?= Right (Map.fromList [(Red, 1 :: Int), (Blue, 2)])
    , testCase "an unknown key names the choices" $ do
        l <- load (from (fromText json "{\"m\": {\"purple\": 1}}")) >>= either (assertFailure . show) pure
        case extractAt (keyPath "m") l :: Either ConfigErrors (Map.Map Colour Int) of
            Left es -> assertBool (show es) ("Red" `Text.isInfixOf` renderErrors es)
            Right v -> assertFailure (show v)
    ]

------------------------------------------------------------------------
-- Named pipes

#if defined(mingw32_HOST_OS)
pipes :: [TestTree]
pipes = []
#else
pipes :: [TestTree]
pipes =
  [ testCase "a named pipe is refused at once, not waited on forever" $ Jail.withJail $ \j -> do
      let path = Jail.jailDirectory j ++ "/App.json"
      createNamedPipe path (unionFileModes ownerReadMode ownerWriteMode)
      r <- timeout 10000000 (load (from (fileExact json path)))
      case r of
        Nothing -> assertFailure "blocked on the pipe"
        Just (Left es) -> assertBool (show es) ("named pipe" `Text.isInfixOf` renderErrors es)
        Just (Right _) -> assertFailure "read a pipe"
  ]
#endif
