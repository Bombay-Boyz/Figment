{- | Look inside a running service's configuration over HTTP.

> rt <- either (die . Text.unpack . renderErrors) pure =<< startRuntime fig extract
> let cfg = exposeSources . exposeErrors . allowReload $ statusOnly
> Warp.run 8080 (mountAt ["_figment"] cfg rt myApp)

serves, next to @myApp@:

+---------------------------+----------------------------------------------+
| @GET  \/_figment\/status@  | @{\"version\":3,\"healthy\":true}@ (always on) |
| @GET  \/_figment\/sources@ | where every key came from; never the values  |
| @GET  \/_figment\/errors@  | the last failed reload, if any               |
| @GET  \/_figment\/schema@  | JSON Schema (draft 2020-12)                  |
| @GET  \/_figment\/schema.md@ | a Markdown settings reference              |
| @POST \/_figment\/reload@  | run the providers again                      |
+---------------------------+----------------------------------------------+

Only @status@ is on by default. The others describe your deployment (file
names, environment variable names) or change it (@reload@), so you opt in
to each, and every request passes through the hook you give to
'authorise' first. Put the endpoints on an internal port, or behind that
hook, never on the open internet. Values are never served: not by
@sources@, not by @schema@ (secrets and anything containing them are
withheld from defaults and examples there too).

This is a plain WAI 'Application', so it works with Warp directly, with
Servant as a @Raw@ endpoint, and with any other WAI framework.
-}
module Figment.Wai (
    -- * Choosing endpoints
    Endpoints,
    statusOnly,
    exposeSources,
    exposeErrors,
    exposeSchema,
    allowReload,
    authorise,

    -- * Serving
    configApp,
    mountAt,
) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.List (stripPrefix)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TE
import GHC.Stack (SrcLoc (..))
import Network.HTTP.Types (
    Method,
    Status,
    hAllow,
    hCacheControl,
    hContentType,
    methodGet,
    methodPost,
    mkStatus,
    status200,
    status403,
    status404,
    status405,
 )
import Network.Wai (Application, Middleware, Request, Response, pathInfo, requestMethod, responseLBS)

import Figment.Error (renderErrors)
import Figment.Metadata (Pos (..), Source (..))
import Figment.Path (renderPath)
import Figment.Profile (profileName)
import Figment.Report (Entry (..), sources)
import Figment.Runtime (Runtime, Snapshot (..), lastReloadError, reload, snapshot)
import Figment.Schema (Schema, renderJsonSchema, renderMarkdown)

{- | Which endpoints exist, and who may use them. Start from
'statusOnly' and switch things on.
-}
data Endpoints = Endpoints
    { optSources :: Bool
    , optErrors :: Bool
    , optSchema :: Maybe Schema
    , optReload :: Bool
    , optAuthorise :: Request -> IO Bool
    }

-- | Only @status@ is served; everything is allowed.
statusOnly :: Endpoints
statusOnly = Endpoints False False Nothing False (const (pure True))

{- | Serve @sources@: which provider, file, position and native name
(@APP_DB__PORT@, @--port@) supplied each key. No values.
-}
exposeSources :: Endpoints -> Endpoints
exposeSources o = o{optSources = True}

-- | Serve @errors@: the report of the last failed reload.
exposeErrors :: Endpoints -> Endpoints
exposeErrors o = o{optErrors = True}

{- | Serve @schema@ (JSON Schema) and @schema.md@ (a Markdown settings
reference) for this schema; see "Figment.Schema".
-}
exposeSchema :: Schema -> Endpoints -> Endpoints
exposeSchema s o = o{optSchema = Just s}

{- | Serve @POST reload@. A reload that fails keeps the current
configuration, as 'reload' does.
-}
allowReload :: Endpoints -> Endpoints
allowReload o = o{optReload = True}

{- | Decide, for every request to an endpoint that exists, whether it may
proceed; a refusal is a @403@. The hook sees the whole request, so it can
check a bearer token (which may itself come from the configuration) or
the peer address.
-}
authorise :: (Request -> IO Bool) -> Endpoints -> Endpoints
authorise f o = o{optAuthorise = f}

{- | The endpoints, with paths relative to where they are mounted
(@\/status@, @\/sources@, ...). Anything else is a @404@; a known path
with the wrong method is a @405@. Endpoints that are switched off are a
@404@ too, so their existence is not revealed.
-}
configApp :: Endpoints -> Runtime a -> Application
configApp o rt req respond = case route (pathInfo req) of
    Nothing -> respond (failure status404 "not found")
    Just (method, act) -> do
        permitted <- optAuthorise o req
        if not permitted
            then respond (failure status403 "forbidden")
            else
                if requestMethod req /= method
                    then respond (methodNotAllowed method)
                    else act >>= respond
  where
    route :: [Text] -> Maybe (Method, IO Response)
    route = \case
        ["status"] -> Just (methodGet, statusResponse rt)
        ["sources"] | optSources o -> Just (methodGet, sourcesResponse rt)
        ["errors"] | optErrors o -> Just (methodGet, errorsResponse rt)
        ["schema"] | Just s <- optSchema o -> Just (methodGet, pure (textResponse "application/schema+json; charset=utf-8" (renderJsonSchema s)))
        ["schema.md"] | Just s <- optSchema o -> Just (methodGet, pure (textResponse "text/markdown; charset=utf-8" (renderMarkdown s)))
        ["reload"] | optReload o -> Just (methodPost, reloadResponse rt)
        _ -> Nothing

{- | Serve the endpoints under a path prefix and pass every other request on
to the wrapped application.

> mountAt ["_figment"] options runtime myApp

The prefix is removed from 'pathInfo' before 'configApp' sees the
request. Mounting the endpoints under a prefix you did not choose to
publish (an internal-only path) is a convenient second line of defence
next to 'authorise'.
-}
mountAt :: [Text] -> Endpoints -> Runtime a -> Middleware
mountAt prefix o rt next req respond = case stripPrefix prefix (pathInfo req) of
    Just rest -> configApp o rt req{pathInfo = rest} respond
    Nothing -> next req respond

statusResponse :: Runtime a -> IO Response
statusResponse rt = do
    s <- snapshot rt
    failed <- lastReloadError rt
    pure (json status200 (Aeson.object ["version" .= snapshotVersion s, "healthy" .= null failed]))

sourcesResponse :: Runtime a -> IO Response
sourcesResponse rt = do
    s <- snapshot rt
    pure
        ( json
            status200
            ( Aeson.object
                [ "version" .= snapshotVersion s
                , "sources" .= map entryJson (sources (snapshotLoaded s))
                ]
            )
        )

errorsResponse :: Runtime a -> IO Response
errorsResponse rt = do
    failed <- lastReloadError rt
    pure (json status200 (Aeson.object ["lastReloadError" .= fmap renderErrors failed]))

reloadResponse :: Runtime a -> IO Response
reloadResponse rt = do
    before <- snapshotVersion <$> snapshot rt
    r <- reload rt
    case r of
        Right v -> pure (json status200 (Aeson.object ["version" .= v, "changed" .= (v /= before)]))
        Left es ->
            pure
                ( json
                    unprocessable
                    ( Aeson.object
                        [ "error" .= renderErrors es
                        , "version" .= before
                        , "note" .= ("the previous configuration is still in force" :: Text)
                        ]
                    )
                )

unprocessable :: Status
unprocessable = mkStatus 422 "Unprocessable Entity"

entryJson :: Entry -> Aeson.Value
entryJson e =
    Aeson.object
        [ "path" .= renderPath (entryPath e)
        , "kind" .= entryKind e
        , "provider" .= entryProvider e
        , "source" .= fmap renderSource (entrySource e)
        , "line" .= fmap posLine (entryPos e)
        , "column" .= fmap posColumn (entryPos e)
        , "native" .= entryNative e
        , "profile" .= fmap profileName (entryProfile e)
        ]
  where
    renderSource = \case
        FileSource p -> Text.pack p
        CodeSource loc -> Text.pack (srcLocFile loc ++ ":" ++ show (srcLocStartLine loc))
        CustomSource t -> t

json :: Status -> Aeson.Value -> Response
json st v =
    responseLBS
        st
        [(hContentType, "application/json; charset=utf-8"), (hCacheControl, "no-store")]
        (Aeson.encode v)

textResponse :: ByteString -> Text -> Response
textResponse ct t =
    responseLBS
        status200
        [(hContentType, ct), (hCacheControl, "no-store")]
        (LBS.fromStrict (TE.encodeUtf8 t))

failure :: Status -> Text -> Response
failure st msg = json st (Aeson.object ["error" .= msg])

methodNotAllowed :: Method -> Response
methodNotAllowed allowed =
    responseLBS
        status405
        [(hContentType, "application/json; charset=utf-8"), (hAllow, allowed)]
        (Aeson.encode (Aeson.object ["error" .= ("method not allowed" :: Text)]))
