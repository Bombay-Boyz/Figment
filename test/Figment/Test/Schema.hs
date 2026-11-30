{-# LANGUAGE OverloadedStrings #-}

{- | Tests for "Figment.Schema": the derivation matches the decoder, the
annotations behave, the validator reports every problem, and the Markdown
and JSON Schema output is stable.
-}
module Figment.Test.Schema (tests) where

import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, NominalDiffTime, UTCTime)
import GHC.Generics (Generic)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)

import Figment
import Figment.Decode (rootContext)
import Figment.Schema
import Figment.Value qualified as V

------------------------------------------------------------------------
-- Types under test

data Level = Debug | Info | Warn
    deriving stock (Eq, Show, Generic)

instance FromConfig Level where fromConfig = genericDecoder defaultOptions
instance HasSchema Level

newtype TokenCfg = TokenCfg {tokenValue :: Secret Text}
    deriving stock (Show, Generic)

instance FromConfig TokenCfg where fromConfig = genericDecoder defaultOptions
instance HasSchema TokenCfg

data Auth
    = NoAuth
    | Token TokenCfg
    | Basic Text Text
    deriving stock (Show, Generic)

instance FromConfig Auth where fromConfig = genericDecoder defaultOptions
instance HasSchema Auth

newtype Port = Port Int
    deriving stock (Eq, Show, Generic)

instance FromConfig Port where fromConfig = genericDecoder defaultOptions
instance HasSchema Port

data Db = Db
    { dbUrl :: Text
    , poolSize :: Maybe Int
    }
    deriving stock (Show, Generic)

instance FromConfig Db where fromConfig = genericDecoder snakeOptions
instance HasSchema Db where schemaOf = genericSchema snakeOptions

data App = App
    { host :: Text
    , port :: Port
    , debug :: Bool
    , level :: Level
    , auth :: Auth
    , database :: Db
    , tags :: [Text]
    , limits :: Map.Map Text Int
    , timeout :: NominalDiffTime
    , started :: Maybe UTCTime
    , since :: Day
    , pair :: (Int, Double)
    , ratio :: Double
    , small :: Word
    }
    deriving stock (Show, Generic)

instance FromConfig App where fromConfig = genericDecoder defaultOptions
instance HasSchema App

snakeOptions :: Options
snakeOptions = defaultOptions{fieldLabelModifier = snakeCase}

decodeApp :: Value -> Either ConfigErrors App
decodeApp = runDecoder fromConfig (rootContext Default [])

------------------------------------------------------------------------

tests :: TestTree
tests =
    testGroup
        "schema"
        [ testGroup "derivation" derivation
        , testGroup "annotations" annotations
        , testGroup "validation" validation
        , testGroup "agreement with the decoder" agreement
        , testGroup "output" outputTests
        ]

app :: Schema
app = schemaFor @App

ok :: Either [AnnotateError] Schema -> Schema
ok = either (error . show) id

props :: Schema -> [Member]
props s = case schemaType s of
    TObject ps _ -> ps
    _ -> []

prop' :: Text -> Schema -> Maybe Member
prop' n s = case filter ((== n) . memberName) (props s) of
    p : _ -> Just p
    [] -> Nothing

derivation :: [TestTree]
derivation =
    [ testCase "a record has its fields in order, Maybe fields are optional and nullable" $ do
        map memberName (props (schemaFor @Db)) @?= ["db_url", "pool_size"]
        map memberRequired (props (schemaFor @Db)) @?= [True, False]
        fmap (schemaNullable . memberSchema) (prop' "pool_size" (schemaFor @Db)) @?= Just True
    , testCase "the field-name options are the decoder's" $
        map memberName (props (genericSchema snakeOptions (Proxy :: Proxy Db))) @?= ["db_url", "pool_size"]
    , testCase "an enumeration lists its constructors" $
        schemaType (schemaFor @Level) @?= TEnum ["Debug", "Info", "Warn"]
    , testCase "a newtype is its payload" $
        schemaType (schemaFor @Port) @?= TInteger (Just (-9223372036854775808)) (Just 9223372036854775807)
    , testCase "a sum with fields is an externally tagged choice" $
        case schemaType (schemaFor @Auth) of
            TOneOf [("NoAuth", Nothing), ("Token", Just t), ("Basic", Just b)] -> do
                fmap memberRequired (case schemaType t of TObject ps _ -> ps; _ -> []) @?= [True]
                fmap (schemaSecret . memberSchema) (case schemaType t of TObject ps _ -> ps; _ -> []) @?= [True]
                schemaType b @?= TTuple [plain (TString PlainString), plain (TString PlainString)]
            other -> assertFailure (show other)
    , testCase "containers, durations and dates" $ do
        fmap (schemaType . memberSchema) (prop' "tags" app) @?= Just (TArray (plain (TString PlainString)) 0)
        fmap (schemaType . memberSchema) (prop' "limits" app)
            @?= Just (TMap (plain (TInteger (Just (-9223372036854775808)) (Just 9223372036854775807))))
        fmap (schemaType . memberSchema) (prop' "timeout" app) @?= Just TDuration
        fmap (schemaType . memberSchema) (prop' "since" app) @?= Just (TString DateFormat)
        fmap (schemaType . memberSchema) (prop' "small" app) @?= Just (TInteger (Just 0) (Just 18446744073709551615))
    ]

annotations :: [TestTree]
annotations =
    [ testCase "documentation, ranges and wildcards are applied by path" $ do
        let s =
                ok $
                    annotate
                        [ ("port", doc "TCP port" <> range 1 65535)
                        , ("database.db_url", doc "Connection string")
                        , ("limits.*", atLeast 0)
                        ]
                        app
        fmap (schemaDoc . memberSchema) (prop' "port" s) @?= Just (Just "TCP port")
        fmap (schemaType . memberSchema) (prop' "port" s) @?= Just (TInteger (Just 1) (Just 65535))
        fmap (schemaType . memberSchema) (prop' "limits" s) @?= Just (TMap (plain (TInteger (Just 0) (Just 9223372036854775807))))
    , testCase "a bound can only narrow the type's own range" $ do
        let s = ok (annotate [("small", atMost 99999999999999999999)] app)
        fmap (schemaType . memberSchema) (prop' "small" s) @?= Just (TInteger (Just 0) (Just 18446744073709551615))
    , testCase "every bad annotation is reported" $
        annotate
            [ ("prot", doc "typo")
            , ("host", range 1 2)
            , ("database.nope.deeper", doc "x")
            , ("port", doc "fine")
            ]
            app
            @?= Left [UnknownPath "prot", NotApplicable "host" "atLeast and atMost", UnknownPath "database.nope.deeper"]
    , testCase "allowed turns text into an enumeration" $ do
        let s = ok (annotate [("host", allowed ["a", "b"])] app)
        fmap (schemaType . memberSchema) (prop' "host" s) @?= Just (TEnum ["a", "b"])
    , testCase "a default makes a field optional, and a secret never gets one" $ do
        let d = V.dict [("host", V.string "localhost"), ("auth", V.dict [("Token", V.dict [("tokenValue", V.string "hunter2")])])]
            s = withDefaults d app
        fmap memberRequired (prop' "host" s) @?= Just False
        fmap (schemaDefault . memberSchema) (prop' "host" s) @?= Just (Just (V.string "localhost"))
        fmap memberRequired (prop' "port" s) @?= Just True
        assertBool "no secret in the markdown" (not ("hunter2" `Text.isInfixOf` renderMarkdown s))
        assertBool "no secret in the json schema" (not ("hunter2" `Text.isInfixOf` renderJsonSchema s))
    ]

validation :: [TestTree]
validation =
    [ testCase "a valid document has no errors" $
        checkSchema (schemaFor @Db) (V.dict [("db_url", V.string "x")]) @?= []
    , testCase "every problem is reported with its path" $ do
        let errs =
                checkSchema
                    (ok (annotate [("port", range 1 65535)] app))
                    ( V.dict
                        [ ("host", V.number 5)
                        , ("port", V.number 70000)
                        , ("debug", V.string "yes")
                        , ("level", V.string "LOUD")
                        , ("surprise", V.bool True)
                        ]
                    )
        sort (map (renderPath . schemaErrorPath) errs)
            @?= sort ["host", "port", "debug", "level", "database", "auth", "tags", "limits", "timeout", "since", "pair", "ratio", "small"]
    , testCase "range messages say what was expected and found" $ do
        let s = ok (annotate [("port", range 1 65535)] app)
            errs = checkSchema s (V.dict [("port", V.number 70000)])
            portErr = [schemaErrorMessage e | e <- errs, renderPath (schemaErrorPath e) == "port"]
        portErr @?= ["expected a value of at most 65535, found 70000"]
    , testCase "unknown keys are errors only when the options reject them" $ do
        let strict = genericSchema (snakeOptions{rejectUnknownFields = True}) (Proxy :: Proxy Db)
            doc' = V.dict [("db_url", V.string "x"), ("extra", V.number 1)]
        checkSchema (schemaFor @Db) doc' @?= []
        map (renderPath . schemaErrorPath) (checkSchema strict doc') @?= ["extra"]
    , testCase "names match without regard to case, as in the decoder" $
        checkSchema (schemaFor @Level) (V.string "wArN") @?= []
    , testCase "a secret's value never appears in an error" $ do
        let errs = checkSchema (schemaFor @Auth) (V.dict [("Token", V.dict [("tokenValue", V.number 123456789)])])
        assertBool (show errs) (not (any (Text.isInfixOf "123456789" . schemaErrorMessage) errs))
        assertBool "but it is still an error" (not (null errs))
    , testCase "a huge exponent is an error, not a hang" $ do
        let errs = checkSchema (schemaFor @Db) (V.dict [("db_url", V.string "x"), ("pool_size", V.mkValue (V.Num (V.Finite (read "1e9999999"))))])
        assertBool (show errs) (not (null errs))
    , testCase "durations" $ do
        let d = schemaFor @NominalDiffTime
        checkSchema d (V.string "1h30m") @?= []
        checkSchema d (V.number 5) @?= []
        assertBool "bad text" (not (null (checkSchema d (V.string "soon"))))
        assertBool "negative" (not (null (checkSchema d (V.number (-1)))))
    , testCase "the report is readable" $
        renderSchemaErrors (checkSchema (schemaFor @Db) (V.dict [("pool_size", V.string "many")]))
            @?= "db_url: expected a required key that is missing\npool_size: expected an integer or null, found string \"many\"\n"
    ]

------------------------------------------------------------------------
-- Documents generated from the schema must decode

agreement :: [TestTree]
agreement =
    [ testProperty "every document that satisfies the schema decodes, and satisfies it" $
        forAll (genValue app) $ \v ->
            case (checkSchema app v, decodeApp v) of
                ([], Right _) -> property True
                (errs, r) -> counterexample (show v ++ "\n" ++ show errs ++ "\n" ++ either (Text.unpack . renderErrors) (const "decoded") r) False
    , testProperty "breaking a required field is caught by the schema" $
        forAll ((,) <$> genValue app <*> elements (map memberName (filter memberRequired (props app)))) $ \(v, k) ->
            case V.valueNode v of
                V.Dict m ->
                    let broken = V.mkValue (V.Dict (Map.delete k m))
                     in property (not (null (checkSchema app broken)))
                _ -> property False
    ]

genValue :: Schema -> Gen Value
genValue s =
    frequency $
        [(1, pure V.null) | schemaNullable s]
            ++ [(6, body (schemaType s))]
  where
    body = \case
        TAny -> V.string <$> word
        TNull -> pure V.null
        TBool -> V.bool <$> arbitrary
        TInteger lo hi -> do
            let l = maybe (-1000) (max (-1000)) lo
                h = max l (maybe (l + 1000) (min (l + 100000)) hi)
            n <- choose (l, h)
            pure (V.number (fromInteger n))
        TNumber lo hi -> do
            let l = maybe (-1000) (max (-1000)) lo
                h = max l (maybe (l + 1000) (min (l + 100000)) hi)
            n <- choose (truncate (l * 2) :: Integer, truncate (h * 2))
            pure (V.number (fromInteger n / 2))
        TString PlainString -> V.string <$> word
        TString DateFormat -> V.string <$> elements ["2024-01-31", "1999-12-31", "2000-02-29"]
        TString TimeFormat -> V.string <$> elements ["12:30:00", "00:00:01"]
        TString DateTimeFormat -> V.string <$> elements ["2024-01-31T10:20:30Z", "2024-01-31T10:20:30+05:30"]
        TString LocalDateTimeFormat -> V.string <$> elements ["2024-01-31T10:20:30"]
        TDuration -> oneof [V.number . fromInteger <$> choose (0, 100000), V.string <$> elements ["30s", "250ms", "1h30m", "2d"]]
        TEnum vs -> V.string <$> (elements vs >>= recase)
        TArray e n -> do
            k <- choose (n, n + 3)
            V.array <$> vectorOf k (genValue e)
        TTuple es -> V.array <$> mapM genValue es
        TObject ps _ -> do
            kept <- mapM (\p -> do keep <- if memberRequired p then pure True else arbitrary; pure (keep, p)) ps
            fields <- sequence [(,) (memberName p) <$> genValue (memberSchema p) | (True, p) <- kept]
            pure (V.dict fields)
        TMap e -> do
            k <- choose (0, 3)
            ks <- vectorOf k word
            vs <- vectorOf k (genValue e)
            pure (V.dict (zip ks vs))
        TOneOf alts -> do
            (t, x) <- elements alts
            case x of
                Nothing -> V.string <$> recase t
                Just e -> (\p -> V.dict [(t, p)]) <$> genValue e
    word = Text.pack <$> (choose (1, 8) >>= \n -> vectorOf n (choose ('a', 'z')))
    recase t = do
        up <- arbitrary
        pure (if up then Text.toUpper t else t)

------------------------------------------------------------------------
-- Output

outputTests :: [TestTree]
outputTests =
    [ testCase "the Markdown reference" $
        renderMarkdown (schemaFor @Db)
            @?= Text.unlines
                [ "| Key | Type | Required | Default | Description |"
                , "| --- | --- | --- | --- | --- |"
                , "| <code>db_url</code> | string | yes |  |  |"
                , "| <code>pool_size</code> | integer or null | no |  |  |"
                ]
    , testCase "a description cannot break the table" $ do
        let s = ok (annotate [("db_url", doc "a | b\nc <script>")] (schemaFor @Db))
            ls = Text.lines (renderMarkdown s)
        length ls @?= 4
        assertBool (show ls) ("a &#124; b c &lt;script&gt;" `Text.isInfixOf` (ls !! 2))
    , testCase "the JSON Schema" $
        renderJsonSchema (schemaFor @Db)
            @?= Text.unlines
                [ "{"
                , "  \"$schema\": \"https://json-schema.org/draft/2020-12/schema\","
                , "  \"additionalProperties\": true,"
                , "  \"properties\": {"
                , "    \"db_url\": {"
                , "      \"type\": \"string\""
                , "    },"
                , "    \"pool_size\": {"
                , "      \"anyOf\": ["
                , "        {"
                , "          \"maximum\": 9223372036854775807,"
                , "          \"minimum\": -9223372036854775808,"
                , "          \"type\": \"integer\""
                , "        },"
                , "        {"
                , "          \"type\": \"null\""
                , "        }"
                , "      ]"
                , "    }"
                , "  },"
                , "  \"required\": ["
                , "    \"db_url\""
                , "  ],"
                , "  \"type\": \"object\""
                , "}"
                ]
    ]
