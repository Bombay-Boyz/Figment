{- | A conformance suite for 'Provider's: the behaviour every source of
configuration must have, written once.

If you write your own provider (a database, a secrets manager, a
service-discovery client), give this module some inputs your provider
should accept, some it should reject, and some that are too big, and it
checks everything that Figment's other sources promise:

> import Figment.Provider.Conformance
>
> tests :: TestTree
> tests = conformanceTests (conformance "my provider")
>   { cfValid = [valid "one key" (myProvider "port=1") (Just (object ["port" .= (1 :: Int)]))]
>   , cfInvalid = [invalid "garbage" (myProvider "\0\0")]
>   , cfOversized = [oversized "wide" tinyLimits (myProvider bigInput)]
>   }

A provider that needs fixtures (a directory of files, say) uses t'Setup'
instead of 'plain' so the fixtures exist while the checks run.

What is checked, for every valid input:

* it loads, and gives the value you expected;
* it never throws, and gives the same answer twice, and from several
  threads at once;
* every value records which provider and profile it came from;
* the tree it produces is within the default t'Limits';
* with limits one below the tree's size it fails instead of producing a
  tree that is too big;
* merging it with itself changes nothing ('Figment.Core.merge' and
  'Figment.Core.join' are idempotent for any single provider);
* its metadata names it and can render any key path.

For every invalid input: it fails (never throws), every error names the
source, and the report can be rendered. For every oversized input: it
fails with a resource-limit error, in bounded time.

Limits are counted as documented on 'Figment.Limits.Limits': the root
dictionary is depth 1, and 'maxNodes' counts the values below it.
-}
module Figment.Provider.Conformance (
    Conformance (..),
    Case (..),
    Setup (..),
    plain,
    valid,
    invalid,
    oversized,
    conformance,
    conformanceTests,

    -- * The pieces, for providers that need only some of them
    nodeCount,
    treeDepth,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (replicateM, unless, when)
import Data.Aeson qualified as Aeson
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text qualified as Text
import Data.Vector qualified as Vector
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

import Figment.Aeson (toAeson)
import Figment.Core
import Figment.Error
import Figment.Limits
import Figment.Metadata
import Figment.Path
import Figment.Profile
import Figment.Value hiding (null)

-- | An input the provider must accept.
data Case p = Case
    { caseName :: String
    , caseSetup :: Setup p
    , caseExpect :: Maybe Aeson.Value
    {- ^ what the selected profile must look like (provenance ignored);
    'Nothing' skips the comparison
    -}
    }

-- | What to test.
data Conformance p = Conformance
    { cfName :: String
    , cfValid :: [Case p]
    , cfInvalid :: [(String, Setup p)]
    -- ^ inputs that must be rejected
    , cfOversized :: [(String, Limits, Setup p)]
    -- ^ inputs that exceed the given limits and must be rejected for it
    }

{- | How to obtain a provider for one test. Most providers are plain
values ('plain'); one that needs fixtures (a directory, a server, a
temporary file) wraps its set-up and tear-down in t'Setup', which runs
around every check.
-}
newtype Setup p = Setup (forall r. (p -> IO r) -> IO r)

-- | A provider that needs no set-up.
plain :: p -> Setup p
plain p = Setup ($ p)

use :: Setup p -> (p -> IO r) -> IO r
use (Setup f) = f

-- | A valid input that is a plain value.
valid :: String -> p -> Maybe Aeson.Value -> Case p
valid n p = Case n (plain p)

-- | An invalid input that is a plain value.
invalid :: String -> p -> (String, Setup p)
invalid n p = (n, plain p)

-- | An oversized input that is a plain value.
oversized :: String -> Limits -> p -> (String, Limits, Setup p)
oversized n l p = (n, l, plain p)

-- | A suite with no inputs yet; fill in the fields you have.
conformance :: String -> Conformance p
conformance name = Conformance name [] [] []

-- | The number of values below the root dictionary of a dictionary.
nodeCount :: Dict -> Int
nodeCount = sum . map count . Map.elems
  where
    count v =
        1 + case valueNode v of
            Dict m -> nodeCount m
            Array xs -> sum (map count (Vector.toList xs))
            _ -> 0

-- | Container nesting; the root dictionary is 1.
treeDepth :: Dict -> Int
treeDepth d = 1 + maximum (0 : map depth (Map.elems d))
  where
    depth v = case valueNode v of
        Dict m -> treeDepth m
        Array xs -> maximum (0 : map depth (toList xs)) + 1
        _ -> 0

-- | The whole suite as a tasty tree.
conformanceTests :: (Provider p) => Conformance p -> TestTree
conformanceTests c =
    testGroup
        ("conformance: " ++ cfName c)
        [ testGroup "valid input" (map validTests (cfValid c))
        , testGroup "invalid input" [invalidTest n st | (n, st) <- cfInvalid c]
        , testGroup "oversized input" [oversizedTest n l st | (n, l, st) <- cfOversized c]
        ]

loadOne :: (Provider p) => Limits -> p -> IO (Either ConfigErrors Loaded)
loadOne lim p = load (withLimits lim (from p))

loadedOrFail :: (Provider p) => Limits -> p -> IO Loaded
loadedOrFail lim p =
    loadOne lim p >>= \case
        Left es -> assertFailure ("expected the input to load, but it failed:\n" ++ Text.unpack (renderErrors es))
        Right l -> pure l

stripped :: Loaded -> Map Profile Dict
stripped = Map.map (Map.map stripTags) . loadedData

validTests :: (Provider p) => Case p -> TestTree
validTests (Case name setup expected) =
    testGroup
        name
        [ testCase "loads, and gives the expected value" $ use setup $ \p -> do
            l <- loadedOrFail defaultLimits p
            case expected of
                Nothing -> pure ()
                Just e -> toAeson (selected l) @?= e
        , testCase "provide never throws" $ use setup $ \p -> do
            r <- try (provide defaultLimits p >>= evaluate . either (const 0) Map.size)
            case r of
                Left (ex :: SomeException) -> assertFailure ("provide threw: " ++ show ex)
                Right (_ :: Int) -> pure ()
        , testCase "gives the same answer every time" $ use setup $ \p -> do
            a <- loadedOrFail defaultLimits p
            b <- loadedOrFail defaultLimits p
            loadedData a @?= loadedData b
        , testCase "gives the same answer from several threads" $ use setup $ \p -> do
            vars <- replicateM 8 newEmptyMVar
            mapM_
                ( \v -> forkIO $ do
                    r <- try (loadOne defaultLimits p >>= evaluate . fmap loadedData)
                    putMVar v (r :: Either SomeException (Either ConfigErrors (Map Profile Dict)))
                )
                vars
            rs <- mapM takeMVar vars
            let oks = [d | Right (Right d) <- rs]
            assertBool "every thread loads" (length oks == 8)
            assertBool "all threads agree" (and (zipWith (==) oks (drop 1 oks)))
        , testCase "every value records its provider and profile" $ use setup $ \p -> do
            l <- loadedOrFail defaultLimits p
            let untagged' = [pathOf k | (_, d) <- Map.toList (loadedData l), (k, v) <- leaves d, not (tagged v)]
                tagged v = isJust (tagMeta (valueTag v)) && isJust (tagProfile (valueTag v))
            unless (null untagged') $
                assertFailure ("values with no recorded source: " ++ show (take 5 untagged'))
        , testCase "stays within the default limits" $ use setup $ \p -> do
            l <- loadedOrFail defaultLimits p
            mapM_ (checkWithin defaultLimits) (Map.elems (loadedData l))
        , testCase "fails rather than exceed tighter limits" $ use setup $ \p -> do
            l <- loadedOrFail defaultLimits p
            let nodes = maximum (0 : map nodeCount (Map.elems (loadedData l)))
                depth = maximum (1 : map treeDepth (Map.elems (loadedData l)))
            when (nodes >= 2) $ tighter p (maxDepth defaultLimits) (nodes - 1)
            when (depth >= 2) $ tighter p (depth - 1) (maxNodes defaultLimits)
        , testCase "merging it with itself changes nothing" $ use setup $ \p -> do
            l <- loadedOrFail defaultLimits p
            let once = stripped l
            twiceMerge <- load (merge p (from p))
            twiceJoin <- load (join p (from p))
            either (const (assertFailure "merge with itself failed")) (\x -> stripped x @?= once) twiceMerge
            either (const (assertFailure "join with itself failed")) (\x -> stripped x @?= once) twiceJoin
        , testCase "its metadata names it and renders any key" $ use setup $ \p -> do
            let m = metadata p
            assertBool "a non-empty name" (not (Text.null (metaName m)))
            let rendered = [interpolate m prof k | prof <- [Default, Global], k <- sampleKeys]
            n <- evaluate (sum (map Text.length rendered))
            assertBool "renders" (n >= 0)
        ]
  where
    tighter p d n = case mkLimits d n of
        Left _ -> pure ()
        Right lim ->
            loadOne lim p >>= \case
                Left _ -> pure ()
                Right l' -> mapM_ (checkWithin lim) (Map.elems (loadedData l'))

checkWithin :: Limits -> Dict -> Assertion
checkWithin lim d = do
    assertBool
        ("more values than the limit of " ++ show (maxNodes lim) ++ ": " ++ show (nodeCount d))
        (nodeCount d <= maxNodes lim)
    assertBool
        ("nested deeper than the limit of " ++ show (maxDepth lim) ++ ": " ++ show (treeDepth d))
        (treeDepth d <= maxDepth lim)

invalidTest :: (Provider p) => String -> Setup p -> TestTree
invalidTest name setup =
    testGroup
        name
        [ testCase "provide never throws" $ use setup $ \p -> do
            r <- try (provide defaultLimits p >>= evaluate . either (length . errorList) (const 0))
            case r of
                Left (ex :: SomeException) -> assertFailure ("provide threw: " ++ show ex)
                Right (_ :: Int) -> pure ()
        , testCase "is rejected, and every error names its source" $ use setup $ \p ->
            loadOne defaultLimits p >>= \case
                Right _ -> assertFailure "expected the input to be rejected"
                Left es -> do
                    let sourced = [isJust (errorMetadata e) | e <- errorList es]
                    assertBool "every error has a source" (and sourced)
                    n <- evaluate (Text.length (renderErrors es))
                    assertBool "the report has text" (n > 0)
        ]

oversizedTest :: (Provider p) => String -> Limits -> Setup p -> TestTree
oversizedTest name lim setup =
    testCase name $ use setup $ \p -> do
        r <- timeout 20000000 (loadOne lim p >>= evaluate)
        case r of
            Nothing -> assertFailure "did not finish within 20 seconds"
            Just (Right _) -> assertFailure "expected the input to be rejected for exceeding the limits"
            Just (Left es) ->
                assertBool
                    ("expected a resource-limit error, got: " ++ Text.unpack (renderErrors es))
                    (any (isLimit . errorKind) (errorList es))
  where
    isLimit = \case
        DepthExceeded _ -> True
        TooManyNodes _ -> True
        TooManyBytes _ -> True
        _ -> False

leaves :: Dict -> [(Path, Value)]
leaves = concatMap (go root) . Map.toList
  where
    go p (k, v) = walk (p /. k) v
    walk p v =
        (p, v) : case valueNode v of
            Dict m -> concatMap (go p) (Map.toList m)
            Array xs -> concat [walk (p /# i) x | (i, x) <- zip [0 ..] (Vector.toList xs)]
            _ -> []

pathOf :: Path -> String
pathOf = Text.unpack . renderPath

sampleKeys :: [Path]
sampleKeys = [root, root /. "a", root /. "a" /. "b" /# 0, root /. "with space", root /. "ünï"]
