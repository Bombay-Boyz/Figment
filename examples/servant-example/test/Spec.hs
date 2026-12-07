module Main (main) where

import Data.ByteString.Lazy.Char8 qualified as LBC
import Data.List (isInfixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import Network.HTTP.Types (hAuthorization, methodGet, methodPost, status200, status403, status404)
import Network.Wai (Application)
import Test.Tasty
import Test.Tasty.HUnit

import Figment
import Figment.Jail qualified as Jail
import Figment.Runtime (startRuntime)
import Figment.Wai.Test

import Example.Servant (app)
import Example.Warp (sources)

config :: Text -> Text
config greet = "greeting = \"" <> greet <> "\"\nport = 8080\ntoken = \"s3cret\"\n"

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
    testGroup
        "servant example"
        [ testCase "the API serves /hello" $ withApp $ \_ a -> do
            r <- get a "/hello"
            replyStatus r @?= status200
            LBC.unpack (replyBody r) @?= "Hello, world!\n"
        , testCase "other paths are 404" $ withApp $ \_ a -> do
            r <- get a "/nothing"
            replyStatus r @?= status404
        , testCase "introspection is mounted at /_figment and needs the token" $ withApp $ \_ a -> do
            denied <- get a "/_figment/status"
            replyStatus denied @?= status403
            ok <- call a (request methodGet "/_figment/status" [(hAuthorization, "Bearer s3cret")])
            replyStatus ok @?= status200
            assertBool "status body" ("healthy" `isInfixOf` LBC.unpack (replyBody ok))
        , testCase "reload through the Raw endpoint changes /hello" $ withApp $ \path a -> do
            writeFile path (Text.unpack (config "there"))
            r <- call a (request methodPost "/_figment/reload" [(hAuthorization, "Bearer s3cret")])
            replyStatus r @?= status200
            h <- get a "/hello"
            LBC.unpack (replyBody h) @?= "Hello, there!\n"
        ]

withApp :: (FilePath -> Application -> IO a) -> IO a
withApp act = Jail.withJail $ \j -> do
    path <- Jail.createFile j "example.toml" (config "world")
    r <- startRuntime (sources path) extract
    case r of
        Left es -> assertFailure (Text.unpack (renderErrors es))
        Right rt -> act path (app rt)
