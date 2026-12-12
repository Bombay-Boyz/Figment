{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}

{- | A description of the shape of a configuration, derived from the Haskell
types that are decoded from it.

> data Db = Db { url :: Text, poolSize :: Int } deriving stock Generic
> data App = App { host :: Text, port :: Int, db :: Db } deriving stock Generic
> instance HasSchema Db
> instance HasSchema App
>
> appSchema :: Schema
> appSchema = either (error . show) id $
>   annotate
>     [ ("port", doc "TCP port to listen on" <> range 1 65535)
>     , ("db.url", doc "Connection string")
>     ]
>     (schemaFor @App)

From a t'Schema' you get

* 'renderMarkdown': a settings reference for your documentation,
* 'renderJsonSchema': a JSON Schema (draft 2020-12) that editors use to
  complete and check configuration files, and
* 'checkSchema': validation of a loaded configuration against the schema,
  including the ranges and allowed values that a Haskell type cannot
  express, reporting every problem at once.

The derivation follows the rules of "Figment.Decode" exactly: the same
field-name options, the same treatment of enumerations, sums, newtypes and
positional constructors, and the same notion of an optional field (a
'Maybe'). Pass the same t'Options' to 'genericSchema' that you pass to
'genericDecoder'.

Descriptions, ranges and examples cannot be read from the type, so they
are attached by path with 'annotate'. A path that matches nothing is an
error, so an annotation cannot silently point at a field that was
renamed.
-}
module Figment.Schema (
    -- * Schemas
    Schema (..),
    SType (..),
    StringFormat (..),
    Member (..),
    plain,

    -- * Deriving
    HasSchema (..),
    schemaFor,
    genericSchema,
    GSchema,

    -- * Annotating
    Annotation,
    doc,
    atLeast,
    atMost,
    range,
    allowed,
    example,
    deprecated,
    AnnotateError (..),
    annotate,
    withDefaults,

    -- * Validating
    SchemaError (..),
    checkSchema,
    checkLoaded,
    renderSchemaErrors,

    -- * Documentation and tooling
    renderMarkdown,
    jsonSchema,
    renderJsonSchema,
) where

import Control.Monad ((>=>))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int16, Int32, Int64, Int8)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, maybeToList)
import Data.Proxy (Proxy (..))
import Data.Scientific (Scientific)
import Data.Scientific qualified as Sci
import Data.Sequence (Seq)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TE
import Data.Time (Day, LocalTime, NominalDiffTime, TimeOfDay, UTCTime, ZonedTime)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Data.Word (Word16, Word32, Word64, Word8)
import GHC.Generics
import Numeric.Natural (Natural)

import Figment.Aeson (toAeson)
import Figment.Core (Loaded, selected)
import Figment.Decode
import Figment.Path
import Figment.Value (Node (..), Number (..), Value (..), describe, kindOf, stripTags)

------------------------------------------------------------------------
-- The schema

-- | The shape of one configuration value.
data Schema = Schema
    { schemaType :: SType
    , schemaNullable :: Bool
    -- ^ @null@ is accepted (a 'Maybe')
    , schemaDoc :: Maybe Text
    , schemaDefault :: Maybe Value
    , schemaExamples :: [Value]
    , schemaDeprecated :: Maybe Text
    , schemaSecret :: Bool
    -- ^ never shown in documentation or error messages
    }
    deriving stock (Eq, Show)

-- | A schema with no documentation, default or flags.
plain :: SType -> Schema
plain t = Schema t False Nothing Nothing [] Nothing False

-- | The kind of value.
data SType
    = -- | anything (the 'Value' type)
      TAny
    | TNull
    | TBool
    | -- | integer with optional inclusive bounds
      TInteger (Maybe Integer) (Maybe Integer)
    | -- | number with optional inclusive bounds
      TNumber (Maybe Scientific) (Maybe Scientific)
    | TString StringFormat
    | -- | a number of seconds, or text such as @30s@ or @1h30m@
      TDuration
    | -- | one of these strings (matched without regard to case)
      TEnum [Text]
    | -- | element schema, minimum length
      TArray Schema Int
    | -- | exactly these elements, in order
      TTuple [Schema]
    | -- | the properties, and whether other keys are allowed
      TObject [Member] Bool
    | -- | any keys, all values of this schema
      TMap Schema
    | -- | externally tagged variants: a bare name, or @{ Name = payload }@
      TOneOf [(Text, Maybe Schema)]
    deriving stock (Eq, Show)

-- | Text that is expected to have a particular form.
data StringFormat
    = PlainString
    | DateFormat
    | TimeFormat
    | DateTimeFormat
    | LocalDateTimeFormat
    deriving stock (Eq, Show)

-- | A field of an object.
data Member = Member
    { memberName :: Text
    , memberRequired :: Bool
    , memberSchema :: Schema
    }
    deriving stock (Eq, Show)

------------------------------------------------------------------------
-- Deriving

{- | Types that can describe their configuration shape. Records, enumerations,
sums and newtypes need only an empty instance (@instance HasSchema App@)
when they derive 'Generic' and use 'defaultOptions' for decoding.
-}
class HasSchema a where
    schemaOf :: Proxy a -> Schema
    default schemaOf :: (GSchema (Rep a)) => Proxy a -> Schema
    schemaOf = genericSchema defaultOptions

-- | @schemaFor \@App@.
schemaFor :: forall a. (HasSchema a) => Schema
schemaFor = schemaOf (Proxy :: Proxy a)

-- | The schema that matches @'genericDecoder' o@.
genericSchema :: forall a. (GSchema (Rep a)) => Options -> Proxy a -> Schema
genericSchema o _ = gschema o (Proxy :: Proxy (Rep a))

-- | Generic machinery behind 'genericSchema'.
class GSchema (f :: Type -> Type) where
    gschema :: Options -> Proxy f -> Schema

instance (GCtorsS f) => GSchema (D1 d f) where
    gschema o _ = combine (gctorsS o (Proxy :: Proxy f))

data CtorS = CtorS
    { csTag :: Text
    , csNullary :: Bool
    , csPayload :: Schema
    }

-- The rules of 'Figment.Decode.decodeCtors'.
combine :: [CtorS] -> Schema
combine [c] | not (csNullary c) = csPayload c
combine [c] = (plain (TEnum [csTag c])){schemaNullable = True}
combine cs
    | all csNullary cs = plain (TEnum (map csTag cs))
    | otherwise = plain (TOneOf [(csTag c, if csNullary c then Nothing else Just (csPayload c)) | c <- cs])

{- | Proxy for generic metadata, so that names are read without conjuring
values.
-}
data Px (m :: Meta) (f :: Type -> Type) a = Px

class GCtorsS (f :: Type -> Type) where
    gctorsS :: Options -> Proxy f -> [CtorS]

instance GCtorsS V1 where
    gctorsS _ _ = []

instance (GCtorsS f, GCtorsS g) => GCtorsS (f :+: g) where
    gctorsS o _ = gctorsS o (Proxy :: Proxy f) ++ gctorsS o (Proxy :: Proxy g)

instance (Constructor c, GFieldsS f, GPosS f) => GCtorsS (C1 c f) where
    gctorsS o _ = [CtorS tag (arity == 0) payload]
      where
        tag = Text.pack (constructorTagModifier o (conName (Px :: Px c f ())))
        positional = gpos (Proxy :: Proxy f)
        arity = length positional
        payload
            | arity == 0 = plain (TObject [] True)
            | conIsRecord (Px :: Px c f ()) =
                plain (TObject (gprops o (Proxy :: Proxy f)) (not (rejectUnknownFields o)))
            | otherwise = case positional of
                [single] -> single
                _ -> plain (TTuple positional)

class GFieldsS (f :: Type -> Type) where
    gprops :: Options -> Proxy f -> [Member]

instance (GFieldsS f, GFieldsS g) => GFieldsS (f :*: g) where
    gprops o _ = gprops o (Proxy :: Proxy f) ++ gprops o (Proxy :: Proxy g)

instance GFieldsS U1 where
    gprops _ _ = []

instance (Selector s, HasSchema a) => GFieldsS (S1 s (Rec0 a)) where
    gprops o _ = [Member name (not (schemaNullable s)) s]
      where
        name = Text.pack (fieldLabelModifier o (selName (Px :: Px s (Rec0 a) ())))
        s = schemaOf (Proxy :: Proxy a)

class GPosS (f :: Type -> Type) where
    gpos :: Proxy f -> [Schema]

instance (GPosS f, GPosS g) => GPosS (f :*: g) where
    gpos _ = gpos (Proxy :: Proxy f) ++ gpos (Proxy :: Proxy g)

instance GPosS U1 where
    gpos _ = []

instance (HasSchema a) => GPosS (S1 s (Rec0 a)) where
    gpos _ = [schemaOf (Proxy :: Proxy a)]

-- Base types ----------------------------------------------------------

instance HasSchema Value where schemaOf _ = plain TAny
instance HasSchema Text where schemaOf _ = plain (TString PlainString)
instance HasSchema Char where schemaOf _ = plain (TString PlainString)
instance HasSchema Bool where schemaOf _ = plain TBool
instance HasSchema () where schemaOf _ = plain TNull

instance HasSchema Int where schemaOf = boundedInt
instance HasSchema Int8 where schemaOf = boundedInt
instance HasSchema Int16 where schemaOf = boundedInt
instance HasSchema Int32 where schemaOf = boundedInt
instance HasSchema Int64 where schemaOf = boundedInt
instance HasSchema Word where schemaOf = boundedInt
instance HasSchema Word8 where schemaOf = boundedInt
instance HasSchema Word16 where schemaOf = boundedInt
instance HasSchema Word32 where schemaOf = boundedInt
instance HasSchema Word64 where schemaOf = boundedInt
instance HasSchema Integer where schemaOf _ = plain (TInteger Nothing Nothing)
instance HasSchema Natural where schemaOf _ = plain (TInteger (Just 0) Nothing)

instance HasSchema Double where schemaOf _ = plain (TNumber Nothing Nothing)
instance HasSchema Float where schemaOf _ = plain (TNumber Nothing Nothing)
instance HasSchema Scientific where schemaOf _ = plain (TNumber Nothing Nothing)

boundedInt :: forall a. (Bounded a, Integral a) => Proxy a -> Schema
boundedInt _ = plain (TInteger (Just (toInteger (minBound :: a))) (Just (toInteger (maxBound :: a))))

instance (HasSchema a) => HasSchema (Maybe a) where
    schemaOf _ = (schemaOf (Proxy :: Proxy a)){schemaNullable = True}

instance (HasSchema a) => HasSchema [a] where
    schemaOf _ = plain (TArray (schemaOf (Proxy :: Proxy a)) 0)

instance (HasSchema a) => HasSchema (NonEmpty a) where
    schemaOf _ = plain (TArray (schemaOf (Proxy :: Proxy a)) 1)

instance (HasSchema a) => HasSchema (Vector a) where
    schemaOf _ = plain (TArray (schemaOf (Proxy :: Proxy a)) 0)

instance (HasSchema a) => HasSchema (Seq a) where
    schemaOf _ = plain (TArray (schemaOf (Proxy :: Proxy a)) 0)

instance (HasSchema a) => HasSchema (Set a) where
    schemaOf _ = plain (TArray (schemaOf (Proxy :: Proxy a)) 0)

instance (HasSchema a) => HasSchema (Map.Map k a) where
    schemaOf _ = plain (TMap (schemaOf (Proxy :: Proxy a)))

instance (HasSchema a, HasSchema b) => HasSchema (a, b) where
    schemaOf _ = plain (TTuple [schemaOf (Proxy :: Proxy a), schemaOf (Proxy :: Proxy b)])

instance (HasSchema a, HasSchema b, HasSchema c) => HasSchema (a, b, c) where
    schemaOf _ = plain (TTuple [schemaOf (Proxy :: Proxy a), schemaOf (Proxy :: Proxy b), schemaOf (Proxy :: Proxy c)])

instance HasSchema NominalDiffTime where schemaOf _ = plain TDuration
instance HasSchema Day where schemaOf _ = plain (TString DateFormat)
instance HasSchema TimeOfDay where schemaOf _ = plain (TString TimeFormat)
instance HasSchema LocalTime where schemaOf _ = plain (TString LocalDateTimeFormat)
instance HasSchema ZonedTime where schemaOf _ = plain (TString DateTimeFormat)
instance HasSchema UTCTime where schemaOf _ = plain (TString DateTimeFormat)

instance (HasSchema a) => HasSchema (Secret a) where
    schemaOf _ = (schemaOf (Proxy :: Proxy a)){schemaSecret = True}

instance (HasSchema a) => HasSchema (Tagged a) where
    schemaOf _ = schemaOf (Proxy :: Proxy a)

instance HasSchema RelativePath where schemaOf _ = plain (TString PlainString)

------------------------------------------------------------------------
-- Annotations

-- | A change to the schema at one path. Annotations combine with '<>'.
data Annotation = Annotation
    { annName :: Text
    , annApply :: Schema -> Maybe Schema
    }

instance Semigroup Annotation where
    Annotation n f <> Annotation m g = Annotation (n <> " and " <> m) (f >=> g)

-- | A description.
doc :: Text -> Annotation
doc t = Annotation "doc" (\s -> Just s{schemaDoc = Just t})

-- | A lower bound. A bound can only narrow what the type already allows.
atLeast :: Scientific -> Annotation
atLeast n = Annotation "atLeast" $ \s -> case schemaType s of
    TInteger lo hi -> Just s{schemaType = TInteger (Just (maybe c (max c) lo)) hi}
      where
        c = ceiling n
    TNumber lo hi -> Just s{schemaType = TNumber (Just (maybe n (max n) lo)) hi}
    _ -> Nothing

-- | An upper bound. A bound can only narrow what the type already allows.
atMost :: Scientific -> Annotation
atMost n = Annotation "atMost" $ \s -> case schemaType s of
    TInteger lo hi -> Just s{schemaType = TInteger lo (Just (maybe f (min f) hi))}
      where
        f = floor n
    TNumber lo hi -> Just s{schemaType = TNumber lo (Just (maybe n (min n) hi))}
    _ -> Nothing

-- | @range lo hi@ is @atLeast lo <> atMost hi@.
range :: Scientific -> Scientific -> Annotation
range lo hi = atLeast lo <> atMost hi

-- | Restrict text to these values (matched without regard to case).
allowed :: [Text] -> Annotation
allowed vs = Annotation "allowed" $ \s -> case schemaType s of
    TString PlainString -> Just s{schemaType = TEnum vs}
    _ -> Nothing

-- | An example value. May be given more than once.
example :: Value -> Annotation
example v = Annotation "example" (\s -> Just s{schemaExamples = schemaExamples s ++ [stripTags v]})

-- | Mark as deprecated, with advice.
deprecated :: Text -> Annotation
deprecated t = Annotation "deprecated" (\s -> Just s{schemaDeprecated = Just t})

-- | Why an annotation could not be applied.
data AnnotateError
    = -- | no such path in the schema
      UnknownPath Text
    | -- | the annotation (second) does not apply to the kind of value at the path (first)
      NotApplicable Text Text
    deriving stock (Eq, Show)

data Hit = Missing | Refused | Done Schema

{- | Apply annotations by path, such as @"db.port"@. Inside an array or a
map, @*@ names every element: @"servers.*.host"@. Every problem is
reported, not only the first.
-}
annotate :: [(Text, Annotation)] -> Schema -> Either [AnnotateError] Schema
annotate anns s0 = case reverse errs of
    [] -> Right s
    es -> Left es
  where
    (s, errs) = foldl' step (s0, []) anns
    step (cur, es) (p, ann) = case parsePath p of
        Left _ -> (cur, UnknownPath p : es)
        Right path -> case modifyAt (segments path) (annApply ann) cur of
            Missing -> (cur, UnknownPath p : es)
            Refused -> (cur, NotApplicable p (annName ann) : es)
            Done new -> (new, es)

modifyAt :: [Segment] -> (Schema -> Maybe Schema) -> Schema -> Hit
modifyAt [] f s = maybe Refused Done (f s)
modifyAt (seg : rest) f s = case (schemaType s, seg) of
    (TObject props extra, Key k) -> case break ((== k) . memberName) props of
        (before, p : after) -> inside (modifyAt rest f (memberSchema p)) $ \new ->
            s{schemaType = TObject (before ++ p{memberSchema = new} : after) extra}
        _ -> Missing
    (TArray e n, Key "*") -> inside (modifyAt rest f e) $ \new -> s{schemaType = TArray new n}
    (TMap e, Key "*") -> inside (modifyAt rest f e) $ \new -> s{schemaType = TMap new}
    (TTuple es, Index i)
        | i >= 0
        , (before, e : after) <- splitAt i es ->
            inside (modifyAt rest f e) $ \new -> s{schemaType = TTuple (before ++ new : after)}
    _ -> Missing
  where
    inside (Done x) k = Done (k x)
    inside other _ = other

{- | Fill in defaults from a value, typically the data of a figment that
holds only the defaults. A field that has a default is no longer required.
Secrets never receive a default, so a default password cannot leak into
documentation.
-}
withDefaults :: Value -> Schema -> Schema
withDefaults v s = case (schemaType s, valueNode v) of
    (TObject props extra, Dict m) ->
        s{schemaType = TObject (map (fill m) props) extra}
    (_, Null) -> s
    _
        | hidesValues s -> s
        | otherwise -> s{schemaDefault = Just (stripTags v)}
  where
    fill m p = case Map.lookup (memberName p) m of
        Just x | not (isNull x) -> p{memberRequired = False, memberSchema = withDefaults x (memberSchema p)}
        _ -> p
    isNull (Value _ Null) = True
    isNull _ = False

------------------------------------------------------------------------
-- Validation

-- | A problem found by 'checkSchema'.
data SchemaError = SchemaError
    { schemaErrorPath :: Path
    , schemaErrorMessage :: Text
    }
    deriving stock (Eq, Show)

{- | Check a configuration value against a schema. Every problem is
reported, each with its path. Messages never contain the value of a
t'Secret'.
-}
checkSchema :: Schema -> Value -> [SchemaError]
checkSchema = go root
  where
    go p s v
        | Null <- valueNode v, schemaNullable s = []
        | otherwise = case (schemaType s, valueNode v) of
            (TAny, _) -> []
            (TNull, Null) -> []
            (TBool, Bool _) -> []
            (TInteger lo hi, Num (Finite n))
                | not (sane n) -> [err p "a number too large or too small to check"]
                | not (Sci.isInteger n) -> wrong p s v
                | otherwise -> bounds p s n (fmap fromInteger lo) (fmap fromInteger hi)
            (TNumber lo hi, Num (Finite n))
                | not (sane n) -> [err p "a number too large or too small to check"]
                | otherwise -> bounds p s n lo hi
            (TString _, String _) -> []
            (TDuration, Num (Finite n))
                | not (sane n) || n < 0 -> [err p "a duration of zero or more seconds"]
                | otherwise -> []
            (TDuration, String t)
                | isJust (parseDuration t) -> []
                | otherwise -> [err p "a duration such as 30s, 5m or 1h30m"]
            (TEnum vs, String t)
                | any (sameName t) vs -> []
                | otherwise -> [err p ("one of " <> listOf vs)]
            (TArray e n, Array xs) ->
                [err p ("an array of at least " <> tshow n <> " element" <> (if n == 1 then "" else "s")) | Vector.length xs < n]
                    ++ concat [go (p /# i) e x | (i, x) <- zip [0 ..] (Vector.toList xs)]
            (TTuple es, Array xs)
                | Vector.length xs /= length es ->
                    [err p ("an array of exactly " <> tshow (length es) <> " elements")]
                | otherwise -> concat [go (p /# i) e x | (i, (e, x)) <- zip [0 ..] (zip es (Vector.toList xs))]
            (TObject props extra, Dict m) ->
                [err (p /. memberName q) "a required key that is missing" | q <- props, memberRequired q, not (Map.member (memberName q) m)]
                    ++ concat [go (p /. memberName q) (memberSchema q) x | q <- props, Just x <- [Map.lookup (memberName q) m]]
                    ++ [err (p /. k) "a key that is not allowed here" | not extra, k <- Map.keys m, k `notElem` map memberName props]
            (TMap e, Dict m) -> concat [go (p /. k) e x | (k, x) <- Map.toList m]
            (TOneOf alts, String t) -> case lookupName t alts of
                Just Nothing -> []
                Just (Just _) -> [err p "a variant written as `{ Name = ... }`, because it has fields"]
                Nothing -> [err p ("one of " <> listOf (map fst alts))]
            (TOneOf alts, Dict m) -> case Map.toList m of
                [(k, x)] -> case lookupName k alts of
                    Just (Just e) -> go (p /. k) e x
                    Just Nothing
                        | Null <- valueNode x -> []
                        | otherwise -> [err (p /. k) "no payload, because the variant has no fields"]
                    Nothing -> [err (p /. k) ("one of " <> listOf (map fst alts))]
                _ -> [err p "a dictionary with exactly one key naming a variant"]
            _ -> wrong p s v

    err p what = SchemaError p ("expected " <> what)

    -- a type mismatch: never include the value of a secret
    wrong p s v =
        [ SchemaError
            p
            ( "expected "
                <> typeName (schemaType s)
                <> (if schemaNullable s then " or null" else "")
                <> ", found "
                <> (if schemaSecret s then kindOf (valueNode v) else describe (valueNode v))
            )
        ]

    bounds p s n lo hi =
        [ SchemaError p ("expected " <> what <> secretNote s n)
        | Just what <- [outOfRange n lo hi]
        ]

    secretNote s n = if schemaSecret s then "" else ", found " <> showSci n

    outOfRange n lo hi = case (lo, hi) of
        (Just l, _) | n < l -> Just ("a value of at least " <> showSci l)
        (_, Just h) | n > h -> Just ("a value of at most " <> showSci h)
        _ -> Nothing

    sane n = abs (Sci.base10Exponent n) <= 400
    sameName a b = Text.toCaseFold a == Text.toCaseFold b
    lookupName t alts = case [x | (name, x) <- alts, sameName t name] of
        x : _ -> Just x
        [] -> Nothing
    listOf = Text.intercalate ", " . map (\t -> "`" <> t <> "`")

showSci :: Scientific -> Text
showSci n
    | Sci.isInteger n = Text.pack (Sci.formatScientific Sci.Fixed (Just 0) n)
    | otherwise = Text.pack (Sci.formatScientific Sci.Generic Nothing n)

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-- | The kind of value, for error messages.
typeName :: SType -> Text
typeName = \case
    TAny -> "any value"
    TNull -> "null"
    TBool -> "a boolean"
    TInteger _ _ -> "an integer"
    TNumber _ _ -> "a number"
    TString _ -> "a string"
    TDuration -> "a duration"
    TEnum vs -> "one of " <> Text.intercalate ", " (map (\t -> "`" <> t <> "`") vs)
    TArray _ _ -> "an array"
    TTuple es -> "an array of " <> tshow (length es) <> " elements"
    TObject _ _ -> "a dictionary"
    TMap _ -> "a dictionary"
    TOneOf alts -> "one of " <> Text.intercalate ", " (map (\(t, _) -> "`" <> t <> "`") alts)

{- | Whether this schema, or anything inside it, is a secret. Defaults and
examples are never shown for such a node, because a default for a whole
dictionary would also show the secret inside it.
-}
hidesValues :: Schema -> Bool
hidesValues s = schemaSecret s || inside (schemaType s)
  where
    inside = \case
        TArray e _ -> hidesValues e
        TTuple es -> any hidesValues es
        TObject ms _ -> any (hidesValues . memberSchema) ms
        TMap e -> hidesValues e
        TOneOf alts -> any (maybe False hidesValues . snd) alts
        _ -> False

-- | Validate the selected profile of a loaded configuration.
checkLoaded :: Schema -> Loaded -> [SchemaError]
checkLoaded s = checkSchema s . selected

-- | One line per problem: @path: expected ..., found ...@.
renderSchemaErrors :: [SchemaError] -> Text
renderSchemaErrors = Text.unlines . map line
  where
    line (SchemaError p m) = (if isRoot p then "(top level)" else renderPath p) <> ": " <> m

------------------------------------------------------------------------
-- Markdown

data Row = Row
    { rowKey :: Text
    , rowType :: Text
    , rowRequired :: Bool
    , rowDefault :: Maybe Text
    , rowDoc :: Text
    }

{- | A settings reference: one row per key, with its type, whether it must be
given, its default and its description. Secrets are marked, and their
defaults are never shown. Cell text is escaped, so a description cannot
break the table.
-}
renderMarkdown :: Schema -> Text
renderMarkdown s = Text.unlines (header ++ map row (rows "" s))
  where
    header =
        [ "| Key | Type | Required | Default | Description |"
        , "| --- | --- | --- | --- | --- |"
        ]
    row r =
        "| "
            <> Text.intercalate
                " | "
                [ "<code>" <> html (rowKey r) <> "</code>"
                , html (rowType r)
                , if rowRequired r then "yes" else "no"
                , maybe "" (\d -> "<code>" <> html d <> "</code>") (rowDefault r)
                , html (rowDoc r)
                ]
            <> " |"

rows :: Text -> Schema -> [Row]
rows prefix s = case schemaType s of
    TObject props _ -> concatMap (property prefix) props
    _ -> children prefix s

property :: Text -> Member -> [Row]
property prefix p =
    Row key (typeText sch) (memberRequired p) (defaultText sch) (docText sch)
        : children key sch
  where
    key = if Text.null prefix then memberName p else prefix <> "." <> memberName p
    sch = memberSchema p

children :: Text -> Schema -> [Row]
children key s = case schemaType s of
    TObject props _ -> concatMap (property key) props
    TArray e _ -> below e
    TMap e -> below e
    TTuple es -> concat [nested (key <> "." <> tshow i) e | (i, e) <- zip [0 :: Int ..] es]
    _ -> []
  where
    below = nested (key <> ".*")
    nested k e = case schemaType e of
        TObject _ _ -> Row k (typeText e) True Nothing (docText e) : children k e
        TArray _ _ -> children k e
        TMap _ -> children k e
        _ -> []

docText :: Schema -> Text
docText s =
    Text.unwords $
        maybeToList (schemaDoc s)
            ++ ["Deprecated: " <> d | Just d <- [schemaDeprecated s]]

defaultText :: Schema -> Maybe Text
defaultText s
    | hidesValues s = Nothing
    | otherwise = fmap (TE.decodeUtf8 . LBS.toStrict . Aeson.encode . toAeson) (schemaDefault s)

typeText :: Schema -> Text
typeText s =
    base <> (if schemaNullable s then " or null" else "") <> (if schemaSecret s then " (secret)" else "")
  where
    base = case schemaType s of
        TAny -> "any"
        TNull -> "null"
        TBool -> "boolean"
        TInteger lo hi -> "integer" <> rangeText (fmap fromInteger lo) (fmap fromInteger hi) (fullInt lo hi)
        TNumber lo hi -> "number" <> rangeText lo hi False
        TString PlainString -> "string"
        TString DateFormat -> "date (YYYY-MM-DD)"
        TString TimeFormat -> "time (HH:MM:SS)"
        TString DateTimeFormat -> "date and time with offset"
        TString LocalDateTimeFormat -> "date and time"
        TDuration -> "duration (seconds, or text such as 30s or 1h30m)"
        TEnum vs -> "one of " <> Text.intercalate ", " vs
        TArray e n -> "array of " <> short e <> (if n > 0 then " (at least " <> tshow n <> ")" else "")
        TTuple es -> "array of " <> Text.intercalate ", " (map short es)
        TObject _ _ -> "object"
        TMap e -> "map to " <> short e
        TOneOf alts -> "one of " <> Text.intercalate ", " [t <> maybe "" (const " { ... }") x | (t, x) <- alts]
    short e = case schemaType e of
        TObject _ _ -> "object"
        TArray _ _ -> "array"
        TMap _ -> "map"
        _ -> typeText e
    -- the whole range of a 64-bit integer is not worth printing
    fullInt lo hi = (lo == Just (-(2 ^ (63 :: Int))) && hi == Just (2 ^ (63 :: Int) - 1)) || (lo == Just 0 && hi == Just (2 ^ (64 :: Int) - 1))

rangeText :: Maybe Scientific -> Maybe Scientific -> Bool -> Text
rangeText lo hi hide
    | hide = case lo of
        Just 0 -> ", at least 0"
        _ -> ""
    | otherwise = case (lo, hi) of
        (Just l, Just h) -> ", " <> showSci l <> " to " <> showSci h
        (Just l, Nothing) -> ", at least " <> showSci l
        (Nothing, Just h) -> ", at most " <> showSci h
        _ -> ""

-- | Make text safe inside a table cell.
html :: Text -> Text
html = Text.concatMap esc . Text.map flat
  where
    flat c = if c == '\n' || c == '\r' || c == '\t' then ' ' else c
    esc '&' = "&amp;"
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc '|' = "&#124;"
    esc '`' = "&#96;"
    esc c = Text.singleton c

------------------------------------------------------------------------
-- JSON Schema

{- | A JSON Schema (draft 2020-12). Enumerations are listed in their
canonical case, although Figment also accepts any other case, and the
text form of a duration is described, not matched.
-}
jsonSchema :: Schema -> Aeson.Value
jsonSchema s = case node s of
    Aeson.Object o -> Aeson.Object (KeyMap.insert "$schema" (Aeson.String "https://json-schema.org/draft/2020-12/schema") o)
    other -> other

node :: Schema -> Aeson.Value
node s
    | schemaNullable s
    , schemaType s /= TAny =
        Aeson.object (("anyOf", Aeson.toJSON [obj (typeKeys (schemaType s)), obj [("type", "null")]]) : meta)
    | otherwise = Aeson.object (typeKeys (schemaType s) ++ meta)
  where
    obj = Aeson.object
    meta =
        [("description", Aeson.String d) | Just d <- [schemaDoc s]]
            ++ [("default", toAeson d) | not (hidesValues s), Just d <- [schemaDefault s]]
            ++ [("examples", Aeson.toJSON (map toAeson (schemaExamples s))) | not (null (schemaExamples s)), not (hidesValues s)]
            ++ [("deprecated", Aeson.Bool True) | isJust (schemaDeprecated s)]
            ++ [("writeOnly", Aeson.Bool True) | schemaSecret s]

typeKeys :: SType -> [(Key.Key, Aeson.Value)]
typeKeys = \case
    TAny -> []
    TNull -> [("type", "null")]
    TBool -> [("type", "boolean")]
    TInteger lo hi ->
        ("type", "integer")
            : [("minimum", num (fromInteger l)) | Just l <- [lo]]
            ++ [("maximum", num (fromInteger h)) | Just h <- [hi]]
    TNumber lo hi ->
        ("type", "number")
            : [("minimum", num l) | Just l <- [lo]]
            ++ [("maximum", num h) | Just h <- [hi]]
    TString f -> ("type", "string") : [("format", Aeson.String x) | Just x <- [format f]]
    TDuration -> [("type", Aeson.toJSON [Aeson.String "number", Aeson.String "string"]), ("minimum", num 0)]
    TEnum vs -> [("type", "string"), ("enum", Aeson.toJSON vs)]
    TArray e n -> ("type", "array") : ("items", node e) : [("minItems", Aeson.toJSON n) | n > 0]
    TTuple es ->
        [ ("type", "array")
        , ("prefixItems", Aeson.toJSON (map node es))
        , ("minItems", Aeson.toJSON (length es))
        , ("maxItems", Aeson.toJSON (length es))
        ]
    TObject props extra ->
        [ ("type", "object")
        , ("properties", Aeson.object [(Key.fromText (memberName p), node (memberSchema p)) | p <- props])
        ]
            ++ [("required", Aeson.toJSON [memberName p | p <- props, memberRequired p]) | any memberRequired props]
            ++ [("additionalProperties", Aeson.Bool extra)]
    TMap e -> [("type", "object"), ("additionalProperties", node e)]
    TOneOf alts -> [("anyOf", Aeson.toJSON (map alt alts))]
  where
    num = Aeson.Number
    format = \case
        PlainString -> Nothing
        DateFormat -> Just "date"
        TimeFormat -> Just "time"
        DateTimeFormat -> Just "date-time"
        LocalDateTimeFormat -> Nothing
    alt (tag, Nothing) = Aeson.object [("const", Aeson.String tag)]
    alt (tag, Just e) =
        Aeson.object
            [ ("type", "object")
            , ("properties", Aeson.object [(Key.fromText tag, node e)])
            , ("required", Aeson.toJSON [tag])
            , ("additionalProperties", Aeson.Bool False)
            ]

{- | 'jsonSchema' as indented text with sorted keys, ready to write to a
file such as @app.schema.json@.
-}
renderJsonSchema :: Schema -> Text
renderJsonSchema = (<> "\n") . pretty 0 . jsonSchema

pretty :: Int -> Aeson.Value -> Text
pretty ind = \case
    Aeson.Object o
        | KeyMap.null o -> "{}"
        | otherwise ->
            "{\n"
                <> Text.intercalate ",\n" [pad (ind + 2) <> scalar (Aeson.String (Key.toText k)) <> ": " <> pretty (ind + 2) v | (k, v) <- sortedItems o]
                <> "\n"
                <> pad ind
                <> "}"
    Aeson.Array xs
        | Vector.null xs -> "[]"
        | otherwise ->
            "[\n"
                <> Text.intercalate ",\n" [pad (ind + 2) <> pretty (ind + 2) v | v <- Vector.toList xs]
                <> "\n"
                <> pad ind
                <> "]"
    other -> scalar other
  where
    pad n = Text.replicate n " "
    scalar = TE.decodeUtf8 . LBS.toStrict . Aeson.encode
    sortedItems o = Map.toAscList (Map.fromList (KeyMap.toList o))
