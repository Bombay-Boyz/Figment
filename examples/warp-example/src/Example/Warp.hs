{- | A complete service configured with Figment.

Run it, then try:

> cabal run warp-example -- examples/warp-example/example.toml
> curl localhost:8080/hello
> curl -H 'Authorization: Bearer change-me' localhost:8080/_figment/sources
> curl -H 'Authorization: Bearer change-me' localhost:8080/_figment/schema.md

Edit @greeting@ in the file and either send the process @SIGHUP@ or
@POST /_figment/reload@; the next request sees the new greeting. A
file with a mistake in it is reported (on stderr, and on
@GET /_figment/errors@) and the previous configuration stays in force.
-}
module Example.Warp (
    Config (..),
    sources,
    endpoints,
    app,
    serve,
) where

import Control.Monad (void)
import Data.Bits (xor, (.|.))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Function ((&))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TE
import GHC.Generics (Generic)
import Network.HTTP.Types (hAuthorization, hContentType, status200)
import Network.Wai (Application, Request, requestHeaders, responseLBS)
import Network.Wai.Handler.Warp qualified as Warp
import System.Exit (die)
import System.IO (hPutStrLn, stderr)
import System.Posix.Signals (Handler (..), installHandler, sigHUP)

import Figment
import Figment.Runtime (Runtime, Snapshot (..), reload, snapshot, startRuntime)
import Figment.Schema (HasSchema, schemaFor)
import Figment.Wai

{- | The service's settings. 'HasSchema' gives the schema endpoints; the
'Secret' is never printed, never served, and withheld from the schema's
defaults and examples.
-}
data Config = Config
    { greeting :: Text
    , port :: Int
    , token :: Secret Text
    }
    deriving stock (Generic)
    deriving anyclass (FromConfig, HasSchema)

{- | Where the settings come from: the file (which must exist), then
@EXAMPLE_*@ environment variables on top of it.
-}
sources :: FilePath -> Figment
sources path =
    new
        & merge (required (fileExact toml path))
        & merge (prefixed "EXAMPLE_")

{- | The introspection endpoints, behind the configured bearer token.
The token is read from the /current/ configuration on every request, so
rotating it is a reload away.
-}
endpoints :: Runtime Config -> Endpoints
endpoints rt =
    exposeSources . exposeErrors . allowReload . exposeSchema (schemaFor @Config) . authorise bearer $ statusOnly
  where
    bearer :: Request -> IO Bool
    bearer req = do
        s <- snapshot rt
        let expected = "Bearer " <> TE.encodeUtf8 (revealSecret (token (snapshotValue s)))
        pure (maybe False (sameBytes expected) (lookup hAuthorization (requestHeaders req)))

-- | The application: @GET /hello@, and the endpoints under @/_figment@.
app :: Runtime Config -> Application
app rt = mountAt ["_figment"] (endpoints rt) rt hello
  where
    hello _ respond = do
        s <- snapshot rt
        respond $
            responseLBS
                status200
                [(hContentType, "text/plain; charset=utf-8")]
                (LBS.fromStrict (TE.encodeUtf8 ("Hello, " <> greeting (snapshotValue s) <> "!\n")))

{- | Start the service from a configuration file. Sending the process
@SIGHUP@ reloads the configuration.
-}
serve :: FilePath -> IO ()
serve path = do
    rt <- either (die . Text.unpack . renderErrors) pure =<< startRuntime (sources path) extract
    _ <- installHandler sigHUP (Catch (void (reloadReporting rt))) Nothing
    s <- snapshot rt
    Warp.run (port (snapshotValue s)) (app rt)
  where
    reloadReporting rt =
        reload rt >>= \case
            Left es -> hPutStrLn stderr ("reload failed, keeping the previous configuration:\n" <> Text.unpack (renderErrors es))
            Right v -> hPutStrLn stderr ("configuration is at version " <> show v)

-- | Compare two byte strings without stopping at the first difference.
sameBytes :: BS.ByteString -> BS.ByteString -> Bool
sameBytes a b =
    BS.length a == BS.length b
        && BS.foldl' (.|.) 0 (BS.pack (BS.zipWith xor a b)) == 0
