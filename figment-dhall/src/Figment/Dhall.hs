{- | Dhall as a Figment configuration format.

> import qualified Figment as F
> import qualified Figment.Dhall as Dhall
>
> fig = F.new
>   & F.merge (F.required (F.file Dhall.dhall "config.dhall"))
>   & F.merge (F.prefixed "APP_")

'dhall' is an ordinary 'Figment.Format', so it works with 'Figment.file',
'Figment.fileExact', 'Figment.fromText', 'Figment.required' and
'Figment.nested', and inherits their handling of missing files, parent
directory search, size limits and named pipes.

What becomes configuration:

* records become dictionaries and lists become arrays;
* @Natural@, @Integer@ and @Double@ become numbers, @Bool@ a boolean,
  @Text@ a string (interpolation is evaluated);
* @Optional@: @Some x@ is @x@ and @None T@ is null;
* a union constructor is its value, as @dhall-to-json@ does it: @T.A@
  is the string @\"A\"@ and @T.B 3@ is @3@;
* anything that is not data (a function, a type) is an error.

Safety:

* __Imports are refused__, local, environment, remote and @missing@
  alike. Evaluating a configuration therefore cannot read other files,
  look at the environment or touch the network. Inline what you need, or
  flatten the file first with @dhall resolve@.
* Evaluation is limited in time ('dhallWithTimeout'). Dhall always
  terminates but can take very long (or a lot of memory) to normalise a
  hostile expression; run with @+RTS -M@ if you load Dhall you do not
  trust.
* The result is read by Figment's JSON reader, so 'Figment.maxDepth',
  'Figment.maxNodes' and 'Figment.maxBytes' apply.
* Error messages give Dhall's one-line summary and the position, never
  the offending source, because a configuration may contain secrets. Run
  the @dhall@ tool on the same source for the full explanation.
-}
module Figment.Dhall (
    dhall,
    dhallWithTimeout,
) where

import Control.Exception (AsyncException (..), SomeAsyncException (..), SomeException, evaluate, fromException, throwIO, try)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isDigit)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Scientific (fromFloatDigits)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as Vector
import Data.Void (Void)
import Dhall.Core qualified as Core
import Dhall.Map qualified as DhallMap
import Dhall.Parser qualified as Parser
import Dhall.TypeCheck qualified as TypeCheck
import System.Timeout (timeout)

import Figment.Error (ConfigError, ErrorKind (..), configError)
import Figment.Limits (Limits, maxBytes)
import Figment.Provider.Format (Format (..))
import Figment.Provider.Json (json)
import Figment.Value (Value, stripTags)

-- | The Dhall format, with evaluation limited to ten seconds.
dhall :: Format
dhall = dhallWithTimeout 10_000_000

{- | The Dhall format with a time limit for evaluation, in microseconds. A
negative limit disables it; zero rejects every expression (which is
useful in tests).
-}
dhallWithTimeout :: Int -> Format
dhallWithTimeout micros = Format "Dhall" run
  where
    run :: Limits -> ByteString -> IO (Either ConfigError Value)
    run lim bytes
        | BS.length bytes > maxBytes lim = pure (Left (configError (TooManyBytes (maxBytes lim))))
        | otherwise = case TE.decodeUtf8' bytes of
            Left _ -> pure (Left (configError (SyntaxError "the Dhall source is not valid UTF-8")))
            Right text -> do
                r <- try (timeout micros (evaluate (forced (evaluateDhall text))))
                case r of
                    Left ex -> unexpected ex
                    Right Nothing -> pure (Left (configError (Message ("evaluating the Dhall expression took longer than " <> Text.pack (show (micros `div` 1000)) <> " ms"))))
                    Right (Just (Left failure)) -> pure (Left (configError (kindOf failure)))
                    Right (Just (Right encoded))
                        | BS.length encoded > maxBytes lim -> pure (Left (configError (TooManyBytes (maxBytes lim))))
                        | otherwise -> fmap stripTags <$> formatParse json lim encoded

    -- Resource exhaustion in the evaluator is a failure to report; any other
    -- asynchronous exception (a kill, an interrupt) is not ours to swallow.
    unexpected :: SomeException -> IO (Either ConfigError Value)
    unexpected ex = case fromException ex of
        Just StackOverflow -> pure (Left (configError (Message "evaluating the Dhall expression overflowed the stack")))
        Just HeapOverflow -> pure (Left (configError (Message "evaluating the Dhall expression ran out of memory")))
        _ -> case fromException ex of
            Just (SomeAsyncException _) -> throwIO ex
            Nothing -> pure (Left (configError (Message ("evaluating the Dhall expression failed: " <> summarise (Text.pack (show ex))))))

data Failure
    = Syntax Text
    | Rejected Text

kindOf :: Failure -> ErrorKind
kindOf = \case
    Syntax t -> SyntaxError t
    Rejected t -> Message t

{- | Make the result safe to hand to 'evaluate' inside the time limit: the
evaluation is lazy, so this is where the work actually happens.
-}
forced :: Either Failure ByteString -> Either Failure ByteString
forced r = case r of
    Left (Syntax t) -> Text.length t `seq` r
    Left (Rejected t) -> Text.length t `seq` r
    Right b -> BS.length b `seq` r

-- | Parse, refuse imports, type-check, normalise, convert, encode.
evaluateDhall :: Text -> Either Failure ByteString
evaluateDhall text = do
    parsed <- either (Left . Syntax . summarise . Text.pack . show) Right (Parser.exprFromText sourceName text)
    closed <- maybe (Left (Rejected importsRefused)) Right (withoutImports parsed)
    _ <- either (Left . Rejected . summarise . Text.pack . show) Right (TypeCheck.typeOf closed)
    value <- convert (Core.normalize closed)
    pure (LBS.toStrict (Aeson.encode value))

-- | Fails if there is any import anywhere in the expression.
withoutImports :: Core.Expr s Core.Import -> Maybe (Core.Expr s Void)
withoutImports = traverse (const Nothing)

importsRefused :: Text
importsRefused =
    "Dhall imports are not allowed in a Figment source, because they could read files, the environment or the network; inline them or run `dhall resolve` first"

-- | A normalised, type-correct expression as JSON.
convert :: Core.Expr s Void -> Either Failure Aeson.Value
convert = \case
    Core.Note _ e -> convert e
    Core.BoolLit b -> Right (Aeson.Bool b)
    Core.NaturalLit n -> Right (Aeson.Number (fromIntegral n))
    Core.IntegerLit i -> Right (Aeson.Number (fromInteger i))
    Core.DoubleLit (Core.DhallDouble d)
        | isNaN d || isInfinite d -> Left (Rejected "a Dhall Double that is not a finite number cannot be configuration")
        | otherwise -> Right (Aeson.Number (fromFloatDigits d))
    Core.TextLit (Core.Chunks [] t) -> Right (Aeson.String t)
    Core.ListLit _ xs -> Aeson.Array . Vector.fromList <$> traverse convert (toList xs)
    Core.Some e -> convert e
    Core.App Core.None _ -> Right Aeson.Null
    Core.RecordLit fields -> Aeson.object <$> traverse member (DhallMap.toList fields)
    Core.Field (Core.Union _) selection -> Right (Aeson.String (Core.fieldSelectionLabel selection))
    Core.App (Core.Field (Core.Union _) _) e -> convert e
    _ -> Left (Rejected "the expression is not plain data (it evaluates to a function, a type or an unapplied built-in)")
  where
    member (k, field) = (,) (Key.fromText k) <$> convert (Core.recordFieldValue field)

{- | The name Dhall uses in positions. Fixed, so that 'summarise' can find
the position line.
-}
sourceName :: String
sourceName = "(figment)"

{- | Dhall's own message quotes the offending source and pretty-prints
expressions, which may hold secrets. Keep the headline and the position.
-}
summarise :: Text -> Text
summarise raw =
    Text.intercalate " " (filter (not . Text.null) [headline, position, hint])
  where
    ls = filter (not . Text.null) (map Text.strip (Text.lines (stripAnsi raw)))
    headline = Text.take 200 (fromMaybe "" (listToMaybe ls))
    position = case filter isPosition ls of
        l : _ -> Text.dropWhileEnd (== ':') l
        [] -> ""
    isPosition l =
        Text.pack sourceName `Text.isPrefixOf` l
            && Text.all (\c -> isDigit c || c == ':') (Text.drop (length sourceName) l)
    hint = "(run the dhall tool on the same source for the full explanation)"

-- | Remove ANSI colour sequences.
stripAnsi :: Text -> Text
stripAnsi t = case Text.breakOn "\ESC[" t of
    (before, rest)
        | Text.null rest -> before
        | otherwise ->
            before
                <> stripAnsi (Text.drop 1 (Text.dropWhile (\c -> c < '@' || c > '~') (Text.drop 2 rest)))
