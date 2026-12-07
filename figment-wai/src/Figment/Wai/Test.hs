{- | Call a WAI 'Application' without a socket, for tests.

> reply <- get app "/_figment/status"
> replyStatus reply @?= status200

Works for any 'Application': the endpoints from "Figment.Wai", your own
service, a Servant server.
-}
module Figment.Wai.Test (
    Reply (..),
    call,
    request,
    get,
    post,
) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Network.HTTP.Types (Method, RequestHeaders, ResponseHeaders, Status, decodePathSegments, methodGet, methodPost)
import Network.Wai (Application, Request (..), defaultRequest, responseToStream)
import Network.Wai.Internal (ResponseReceived (..))

-- | What the application answered.
data Reply = Reply
    { replyStatus :: Status
    , replyHeaders :: ResponseHeaders
    , replyBody :: LBS.ByteString
    }
    deriving stock (Show)

-- | A request with the given method, path and headers.
request :: Method -> ByteString -> RequestHeaders -> Request
request m path hs =
    defaultRequest
        { requestMethod = m
        , rawPathInfo = path
        , pathInfo = decodePathSegments path
        , requestHeaders = hs
        }

-- | Run the application on one request and collect the whole response.
call :: Application -> Request -> IO Reply
call app req = do
    slot <- newEmptyMVar
    _ <- app req (\resp -> putMVar slot resp >> pure ResponseReceived)
    resp <- takeMVar slot
    let (st, hs, withBody) = responseToStream resp
    body <- withBody $ \streamingBody -> do
        chunks <- newIORef mempty
        streamingBody (\chunk -> modifyIORef' chunks (<> chunk)) (pure ())
        toLazyByteString <$> readIORef chunks
    pure (Reply st hs body)

-- | @GET@ a path.
get :: Application -> ByteString -> IO Reply
get app path = call app (request methodGet path [])

-- | @POST@ a path with no body.
post :: Application -> ByteString -> IO Reply
post app path = call app (request methodPost path [])
