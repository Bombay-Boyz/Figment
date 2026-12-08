{- | Adding a format, and proving it behaves: the cookbook recipe and the
README's conformance example, compiled and run.
-}
module Docs.Extending (keyValue, tests) where

import Test.Tasty (TestTree)

-- snippet: format-imports
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TE

import Figment
import Figment.Error (configError)
import Figment.Provider.Format (Format (..))
import Figment.Value (stripTags)

-- end snippet

import Data.Text (Text)

-- snippet: conformance
import Figment.Provider.Conformance

-- end snippet

-- snippet: format

{- | Lines of @key=value@. A value is a number or a boolean when it looks
like one, and text otherwise.
-}
keyValue :: Format
keyValue = Format "key=value" parse
  where
    parse lim bytes = case TE.decodeUtf8' bytes of
        Left _ -> pure (Left (configError (SyntaxError "the source is not valid UTF-8")))
        Right text -> case traverse pair (filter (not . Text.null) (Text.lines text)) of
            Left msg -> pure (Left (configError (SyntaxError msg)))
            -- Hand the result to Figment's own JSON reader, which enforces
            -- every limit; the positions it would record are meaningless here.
            Right kvs -> fmap stripTags <$> formatParse json lim (LBS.toStrict (Aeson.encode (Aeson.object kvs)))

    pair line = case Text.breakOn "=" line of
        (key, rest)
            | not (Text.null key)
            , not (Text.null rest) ->
                Right (Key.fromText (Text.strip key) .= typed (Text.strip (Text.drop 1 rest)))
        _ -> Left "a line has no `key=value`"

    typed value = case Aeson.decodeStrict (TE.encodeUtf8 value) of
        Just n@(Aeson.Number _) -> n
        Just b@(Aeson.Bool _) -> b
        _ -> Aeson.String value

-- end snippet

tinyLimits :: Limits
tinyLimits = either (error . show) id (mkLimits 64 10)

hugeInput :: Text
hugeInput = Text.unlines [Text.pack ("key" <> show n <> "=1") | n <- [1 .. 1000 :: Int]]

-- snippet: conformance

tests :: TestTree
tests =
    conformanceTests
        (conformance "key=value")
            { cfValid = [valid "one key" (fromText keyValue "port=1") (Just (Aeson.object ["port" .= (1 :: Int)]))]
            , cfInvalid = [invalid "no equals sign" (fromText keyValue "oops")]
            , cfOversized = [oversized "too many keys" tinyLimits (fromText keyValue hugeInput)]
            }

-- end snippet
