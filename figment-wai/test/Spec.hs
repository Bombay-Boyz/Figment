module Main (main) where

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy.Char8 qualified as LBC
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as TIO
import GHC.Generics (Generic)
import Network.HTTP.Types (hAllow, hContentType, methodGet, mkStatus, status200, status403, status404, status405)
import Network.Wai (Application, pathInfo, requestHeaders, responseLBS)
import Test.Tasty
import Test.Tasty.HUnit

import Figment
import Figment.Jail qualified as Jail
import Figment.Runtime (Runtime, startRuntime)
import Figment.Schema (HasSchema, schemaFor)
import Figment.Wai
import Figment.Wai.Test

data Cfg = Cfg
    { name :: Text
    , port :: Int
    , token :: Secret Text
    }
    deriving stock (Generic)
    deriving anyclass (FromConfig, HasSchema)

good :: Text
good = "{\"name\":\"zq-marker\",\"port\":8080,\"token\":\"hunter2\"}"

changed :: Text
changed = "{\"name\":\"zq-marker\",\"port\":9090,\"token\":\"hunter2\"}"

broken :: Text
broken = "{\"name\":"

-- | A runtime over a JSON file in a fresh jail; the action may rewrite the file.
withRuntime :: (FilePath -> Runtime Cfg -> IO a) -> IO a
withRuntime act = Jail.withJail $ \j -> do
    path <- Jail.createFile j "config.json" good
    r <- startRuntime (from (fileExact json path)) extract
    case r of
        Left es -> assertFailure (Text.unpack (renderErrors es))
        Right rt -> act path rt

body :: Reply -> Aeson.Value
body r = fromMaybe Aeson.Null (Aeson.decode (replyBody r))

text :: Reply -> String
text = LBC.unpack . replyBody

everything :: Endpoints
everything = exposeSources . exposeErrors . allowReload . exposeSchema (schemaFor @Cfg) $ statusOnly

main :: IO ()
main =
    defaultMain $
        testGroup
            "figment-wai"
            [ testCase "status is on by default and reports version and health" $
                withRuntime $ \_ rt -> do
                    r <- get (configApp statusOnly rt) "/status"
                    replyStatus r @?= status200
                    lookup hContentType (replyHeaders r) @?= Just "application/json; charset=utf-8"
                    body r @?= Aeson.object ["version" Aeson..= (1 :: Int), "healthy" Aeson..= True]
            , testCase "everything else is off by default and answers 404" $
                withRuntime $ \_ rt -> do
                    let app = configApp statusOnly rt
                    mapM_
                        (\p -> replyStatus <$> get app p >>= (@?= status404))
                        ["/sources", "/errors", "/schema", "/schema.md", "/reload", "/nope", "/"]
                    replyStatus <$> post app "/reload" >>= (@?= status404)
            , testCase "a known path with the wrong method is 405 and names the right one" $
                withRuntime $ \_ rt -> do
                    let app = configApp everything rt
                    r <- post app "/status"
                    replyStatus r @?= status405
                    lookup hAllow (replyHeaders r) @?= Just "GET"
                    r' <- get app "/reload"
                    replyStatus r' @?= status405
                    lookup hAllow (replyHeaders r') @?= Just "POST"
            , testCase "sources say where each key came from and never show a value" $
                withRuntime $ \path rt -> do
                    r <- get (configApp everything rt) "/sources"
                    replyStatus r @?= status200
                    let out = text r
                    assertBool out ("\"path\":\"port\"" `isInfixOf` out)
                    assertBool out ("JSON file" `isInfixOf` out)
                    assertBool out (path `isInfixOf` out || "config.json" `isInfixOf` out)
                    assertBool "no value is served" (not (any (`isInfixOf` out) ["hunter2", "zq-marker"]))
            , testCase "reload picks up an edit, then reports that nothing changed" $
                withRuntime $ \path rt -> do
                    let app = configApp everything rt
                    TIO.writeFile path changed
                    r <- post app "/reload"
                    replyStatus r @?= status200
                    body r @?= Aeson.object ["version" Aeson..= (2 :: Int), "changed" Aeson..= True]
                    r' <- post app "/reload"
                    body r' @?= Aeson.object ["version" Aeson..= (2 :: Int), "changed" Aeson..= False]
                    s <- get app "/status"
                    body s @?= Aeson.object ["version" Aeson..= (2 :: Int), "healthy" Aeson..= True]
            , testCase "a bad edit keeps the old configuration, is reported, and can be repaired" $
                withRuntime $ \path rt -> do
                    let app = configApp everything rt
                    TIO.writeFile path broken
                    r <- post app "/reload"
                    replyStatus r @?= mkStatus 422 "Unprocessable Entity"
                    assertBool (text r) ("still in force" `isInfixOf` text r)
                    s <- get app "/status"
                    body s @?= Aeson.object ["version" Aeson..= (1 :: Int), "healthy" Aeson..= False]
                    e <- get app "/errors"
                    assertBool (text e) ("config.json" `isInfixOf` text e)
                    assertBool "no secret in any answer" (not (any (("hunter2" `isInfixOf`) . text) [r, s, e]))
                    TIO.writeFile path good
                    r' <- post app "/reload"
                    replyStatus r' @?= status200
                    s' <- get app "/status"
                    body s' @?= Aeson.object ["version" Aeson..= (1 :: Int), "healthy" Aeson..= True]
                    e' <- get app "/errors"
                    body e' @?= Aeson.object ["lastReloadError" Aeson..= Aeson.Null]
            , testCase "the authorisation hook guards every endpoint that exists, and only those" $
                withRuntime $ \_ rt -> do
                    let ok req = pure (lookup "Authorization" (requestHeaders req) == Just "Bearer let-me-in")
                        app = configApp (authorise ok everything) rt
                    replyStatus <$> get app "/status" >>= (@?= status403)
                    replyStatus <$> post app "/reload" >>= (@?= status403)
                    replyStatus <$> get app "/nope" >>= (@?= status404)
                    r <- call app (request methodGet "/status" [("Authorization", "Bearer let-me-in")])
                    replyStatus r @?= status200
                    -- a wrong method is only revealed to someone who is allowed in
                    replyStatus <$> post app "/status" >>= (@?= status403)
            , testCase "the schema is served as JSON Schema and as Markdown, without secrets" $
                withRuntime $ \_ rt -> do
                    let app = configApp everything rt
                    r <- get app "/schema"
                    replyStatus r @?= status200
                    lookup hContentType (replyHeaders r) @?= Just "application/schema+json; charset=utf-8"
                    case body r of
                        Aeson.Object o -> assertBool (text r) (KeyMap.member "$schema" o)
                        other -> assertFailure ("not an object: " ++ show other)
                    m <- get app "/schema.md"
                    replyStatus m @?= status200
                    lookup hContentType (replyHeaders m) @?= Just "text/markdown; charset=utf-8"
                    assertBool (text m) ("port" `isInfixOf` text m)
                    assertBool "no secret" (not ("hunter2" `isInfixOf` text m))
            , testCase "mountAt serves under a prefix and passes everything else on" $
                withRuntime $ \_ rt -> do
                    let inner :: Application
                        inner req respond = respond (responseLBS status200 [] (LBC.pack (show (pathInfo req))))
                        app = mountAt ["_figment"] everything rt inner
                    replyStatus <$> get app "/_figment/status" >>= (@?= status200)
                    replyStatus <$> get app "/_figment/nope" >>= (@?= status404)
                    other <- get app "/hello/world"
                    replyStatus other @?= status200
                    replyBody other @?= "[\"hello\",\"world\"]"
                    -- near misses are not the prefix
                    near <- get app "/_fig"
                    replyBody near @?= "[\"_fig\"]"
                    longer <- get app "/_figmentx/status"
                    replyBody longer @?= "[\"_figmentx\",\"status\"]"
                    -- the bare prefix is the prefix, and has no endpoint of its own
                    replyStatus <$> get app "/_figment" >>= (@?= status404)
            ]
