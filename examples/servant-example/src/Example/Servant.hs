{- | The Warp example's service as a Servant API.

Figment's introspection endpoints are an ordinary WAI 'Application', and
Servant mounts any WAI application as a 'Raw' endpoint: the segments the
route consumed (@_figment@) are already stripped from the path when the
application sees it, so no prefix handling is needed.

> cabal run servant-example -- examples/warp-example/example.toml
> curl localhost:8080/hello
> curl -H 'Authorization: Bearer change-me' localhost:8080/_figment/status

The configuration type, sources and endpoint policy are the Warp
example's, reused unchanged.
-}
module Example.Servant (
    API,
    server,
    app,
    runService,
) where

import Control.Monad.IO.Class (liftIO)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Servant.API (Get, PlainText, Raw, (:<|>) (..), (:>))
import Servant.Server (Server, Tagged (..), serve)

import Example.Warp (Config (..), endpoints, sources)
import Figment (extract, renderErrors)
import Figment.Runtime (Runtime, Snapshot (..), snapshot, startRuntime)
import Figment.Wai (configApp)

-- | @GET /hello@ and everything under @/_figment@.
type API =
    "hello" :> Get '[PlainText] Text
        :<|> "_figment" :> Raw

server :: Runtime Config -> Server API
server rt = hello :<|> Tagged (configApp (endpoints rt) rt)
  where
    hello = liftIO $ do
        s <- snapshot rt
        pure ("Hello, " <> greeting (snapshotValue s) <> "!\n")

app :: Runtime Config -> Wai.Application
app rt = serve (Proxy :: Proxy API) (server rt)

-- | Start the service from a configuration file.
runService :: FilePath -> IO ()
runService path = do
    r <- startRuntime (sources path) extract
    case r of
        Left es -> ioError (userError (Text.unpack (renderErrors es)))
        Right rt -> do
            s <- snapshot rt
            Warp.run (port (snapshotValue s)) (app rt)
