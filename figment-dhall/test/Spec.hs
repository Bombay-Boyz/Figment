module Main (main) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Either (fromRight)
import Data.Text (Text)
import Data.Text qualified as Text
import Test.Tasty
import Test.Tasty.HUnit

import Figment
import Figment.Dhall (dhall, dhallWithTimeout)
import Figment.Provider.Conformance

-- | Evaluate a Dhall source and give back the error text, or the failure.
failure :: Format -> Text -> IO Text
failure fmt src = do
    r <- provide defaultLimits (fromText fmt src)
    case r of
        Left es -> pure (renderErrors es)
        Right _ -> assertFailure "expected the source to be rejected" >> pure ""

mentions :: [Text] -> Text -> Assertion
mentions needles haystack =
    mapM_ (\n -> assertBool (Text.unpack ("expected " <> n <> " in: " <> haystack)) (n `Text.isInfixOf` haystack)) needles

lacks :: [Text] -> Text -> Assertion
lacks needles haystack =
    mapM_ (\n -> assertBool (Text.unpack ("did not expect " <> n <> " in: " <> haystack)) (not (n `Text.isInfixOf` haystack))) needles

limits :: Int -> Int -> Limits
limits d n = fromRight defaultLimits (mkLimits d n)

nat :: Int -> Aeson.Value
nat = Aeson.toJSON

main :: IO ()
main = defaultMain $ testGroup "Figment.Dhall" [conformanceTests suite, behaviour]

suite :: Conformance Data
suite =
    (conformance "Dhall")
        { cfValid =
            [ valid "a record" (fromText dhall "{ port = 8080, host = \"localhost\", debug = False }") (Just (Aeson.object ["port" .= nat 8080, "host" .= ("localhost" :: Text), "debug" .= False]))
            , valid "the empty record" (fromText dhall "{=}") (Just (Aeson.object []))
            , valid "let bindings and arithmetic" (fromText dhall "let base = 8000 in { port = base + 80 }") (Just (Aeson.object ["port" .= nat 8080]))
            , valid "optionals" (fromText dhall "{ a = Some 1, b = None Natural }") (Just (Aeson.object ["a" .= nat 1, "b" .= Aeson.Null]))
            , valid "signed integers" (fromText dhall "{ a = +5, b = -3 }") (Just (Aeson.object ["a" .= nat 5, "b" .= nat (-3)]))
            , valid "text interpolation" (fromText dhall "let n = \"x\" in { s = \"hi ${n}\" }") (Just (Aeson.object ["s" .= ("hi x" :: Text)]))
            , valid "lists of records" (fromText dhall "{ xs = [ { n = 1 }, { n = 2 } ] }") (Just (Aeson.object ["xs" .= [Aeson.object ["n" .= nat 1], Aeson.object ["n" .= nat 2]]]))
            , valid "union constructors" (fromText dhall "let T = < A | B : Natural > in { a = T.A, b = T.B 3 }") (Just (Aeson.object ["a" .= ("A" :: Text), "b" .= nat 3]))
            , valid "a function applied to its argument" (fromText dhall "let twice = \\(n : Natural) -> n * 2 in { v = twice 21 }") (Just (Aeson.object ["v" .= nat 42]))
            ]
        , cfInvalid =
            [ invalid "truncated" (fromText dhall "{ port = ")
            , invalid "a type error" (fromText dhall "{ a = 1 + \"x\" }")
            , invalid "a function is not data" (fromText dhall "{ f = \\(n : Natural) -> n }")
            , invalid "a type is not data" (fromText dhall "{ t = Natural }")
            , invalid "a local import" (fromText dhall "{ a = ./other.dhall }")
            , invalid "an environment import" (fromText dhall "{ a = env:HOME as Text }")
            , invalid "a remote import" (fromText dhall "{ a = https://example.com/x.dhall }")
            , invalid "a missing import" (fromText dhall "{ a = missing }")
            ]
        , cfOversized =
            [ oversized "nested too deeply" (limits 10 100000) (fromText dhall (Text.replicate 100 "{ a = " <> "1" <> Text.replicate 100 " }"))
            , oversized "too many values" (limits 64 100) (fromText dhall ("{ a = [" <> Text.intercalate ", " (replicate 1000 "1") <> "] }"))
            , oversized "too many bytes" (fromRight defaultLimits (withMaxBytes 10 defaultLimits)) (fromText dhall "{ abc = \"defghijklmnop\" }")
            ]
        }

behaviour :: TestTree
behaviour =
    testGroup
        "behaviour"
        [ testCase "imports are refused with an explanation, and nothing is read" $ do
            e <- failure dhall "{ a = ./does-not-exist.dhall }"
            mentions ["imports are not allowed"] e
            lacks ["does-not-exist"] e
        , testCase "an environment import never reaches the environment" $ do
            e <- failure dhall "{ a = env:PATH as Text }"
            mentions ["imports are not allowed"] e
        , testCase "a syntax error names the position and does not echo the source" $ do
            e <- failure dhall "{ secret = \"hunter2\", broken = }"
            mentions ["(figment)"] e
            lacks ["hunter2"] e
        , testCase "a type error does not echo the source" $ do
            e <- failure dhall "{ secret = \"hunter2\", bad = 1 + \"x\" }"
            lacks ["hunter2"] e
        , testCase "a time limit of zero rejects every expression" $ do
            e <- failure (dhallWithTimeout 0) "{ a = 1 }"
            mentions ["took longer"] e
        , testCase "an expression that is not a dictionary is an error" $ do
            _ <- failure dhall "5"
            pure ()
        ]
