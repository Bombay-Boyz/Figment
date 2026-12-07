module Main (main) where

import Data.ByteString.Lazy.Char8 qualified as LBC
import Data.List (isInfixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import Network.HTTP.Types (hAuthorization, methodGet, methodPost, status200, status403)
import Network.Wai (Application)
import Test.Tasty
import Test.Tasty.HUnit

import Figment
import Figment.Jail qualified as Jail
import Figment.Runtime (startRuntime)
import Figment.Wai.Test

import Example.Warp

config :: Text -> Text
config greet = "greeting = \"" <> greet <> "\"\nport = 8080\ntoken = \"s3cret\"\n"

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
    testGroup
        "warp example"
        [ testCase "greets with the configured greeting" $ withApp $ \_ a -> do
            r <- get a "/hello"
            replyStatus r @?= status200
            LBC.unpack (replyBody r) @?= "Hello, world!\n"
        , testCase "introspection needs the bearer token" $ withApp $ \_ a -> do
            denied <- get a "/_figment/status"
            replyStatus denied @?= status403
            wrong <- call a (request methodGet "/_figment/status" [(hAuthorization, "Bearer nope")])
            replyStatus wrong @?= status403
            ok <- call a (request methodGet "/_figment/status" [(hAuthorization, "Bearer s3cret")])
            replyStatus ok @?= status200
        , testCase "sources never reveal the secret" $ withApp $ \_ a -> do
            r <- call a (request methodGet "/_figment/sources" [(hAuthorization, "Bearer s3cret")])
            replyStatus r @?= status200
            assertBool "token value leaked" (not ("s3cret" `isInfixOf` LBC.unpack (replyBody r)))
        , testCase "a reload picks up an edited file" $ withApp $ \path a -> do
            writeFile path (Text.unpack (config "there"))
            r <- call a (request methodPost "/_figment/reload" [(hAuthorization, "Bearer s3cret")])
            replyStatus r @?= status200
            h <- get a "/hello"
            LBC.unpack (replyBody h) @?= "Hello, there!\n"
        , testCase "a broken edit keeps the previous configuration" $ withApp $ \path a -> do
            writeFile path "greeting = "
            r <- call a (request methodPost "/_figment/reload" [(hAuthorization, "Bearer s3cret")])
            assertBool "reload should fail" (replyStatus r /= status200)
            h <- get a "/hello"
            LBC.unpack (replyBody h) @?= "Hello, world!\n"
        ]

withApp :: (FilePath -> Application -> IO a) -> IO a
withApp act = Jail.withJail $ \j -> do
    path <- Jail.createFile j "example.toml" (config "world")
    r <- startRuntime (sources path) extract
    case r of
        Left es -> assertFailure (Text.unpack (renderErrors es))
        Right rt -> act path (app rt)
