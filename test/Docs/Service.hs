-- snippet: service-imports
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- end snippet

{- | Everything in @docs\/tutorial.md@, @docs\/cookbook.md@ and
@docs\/troubleshooting.md@, compiled. The documents copy the marked
regions of this file (@scripts\/sync-docs.py@), and the test suite
fails if a document and this file differ.
-}
module Docs.Service (
    Settings (..),
    Database (..),
    Level (..),
    fromFile,
    loadSettings,
    layered,
    profiled,
    chooseProfile,
    withSecrets,
    overridesWork,
    pureEnvironment,
    report,
    explain,
    startSettings,
    refresh,
    settingsSchema,
    kubernetes,
    dockerSecrets,
    systemd,
    libraryFigment,
    applicationFigment,
    lenient,
) where

-- snippet: service-imports

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Function ((&))
import Data.Text (Text)
import GHC.Generics (Generic)

import Figment qualified as F
import Figment.Provider.Directory qualified as Directory
import Figment.Provider.Env qualified as Env

-- end snippet

import Data.Text qualified as Text
import System.Environment (lookupEnv)
import Test.Tasty.HUnit (Assertion, assertFailure, (@?=))

import Figment.Jail qualified as Jail
import Figment.Report qualified as Report
import Figment.Runtime qualified as Runtime
import Figment.Schema qualified as Schema

-- snippet: service-settings
data Level = Debug | Info | Warn
    deriving stock (Show, Eq, Generic)
    deriving anyclass (F.FromConfig)

data Database = Database
    { url :: Text
    , pool :: Int
    }
    deriving stock (Show, Generic)
    deriving anyclass (F.FromConfig)

data Settings = Settings
    { host :: Text
    , port :: Int
    , level :: Level
    , db :: Database
    , token :: F.Secret Text
    }
    deriving stock (Show, Generic)
    deriving anyclass (F.FromConfig)

-- end snippet

-- snippet: service-first
fromFile :: F.Figment
fromFile = F.from (F.required (F.fileExact F.toml "service.toml"))

loadSettings :: F.Figment -> IO Settings
loadSettings = F.loadExtractOrThrow

-- end snippet

-- snippet: service-layered
layered :: [Text] -> F.Figment
layered args =
    F.new
        & F.merge (F.defaults (Aeson.object ["port" .= (8080 :: Int), "level" .= ("info" :: Text)]))
        & F.merge (F.required (F.fileExact F.toml "service.toml"))
        & F.merge (F.prefixed "APP_" & Env.split "__")
        & F.merge (F.cli args)

-- end snippet

-- snippet: service-profiles
profiled :: F.Profile -> F.Figment
profiled p =
    F.new
        & F.merge (F.nested (F.required (F.fileExact F.toml "profiles.toml")))
        & F.select p

chooseProfile :: IO F.Profile
chooseProfile = F.profileFromEnv "APP_PROFILE" F.Default

-- end snippet

-- snippet: service-secrets
withSecrets :: FilePath -> F.Figment -> F.Figment
withSecrets dir fig =
    fig & F.merge (Directory.directory dir & Directory.split "__")

-- end snippet

-- snippet: service-test
overridesWork :: Assertion
overridesWork = Jail.withJail $ \j -> do
    _ <- Jail.createFile j "service.toml" "host = \"0.0.0.0\"\ntoken = \"t\"\n[db]\nurl = \"postgres://x/y\"\npool = 5\n"
    Jail.setEnv j "APP_PORT" "9000"
    settings <- F.loadExtractOrThrow (layered ["--level=debug"])
    port settings @?= 9000
    level settings @?= Debug

-- end snippet

-- snippet: service-test-pure
pureEnvironment :: Assertion
pureEnvironment = do
    let fig =
            F.from (F.fromText F.toml "port = 1\n")
                & F.merge (Env.fromList [("APP_PORT", "2")] (F.prefixed "APP_"))
    loaded <- F.load fig >>= either (assertFailure . Text.unpack . F.renderErrors) pure
    F.extractAt (F.keyPath "port") loaded @?= Right (2 :: Int)

-- end snippet

-- snippet: service-errors
report :: Text -> IO Text
report toml = do
    loaded <- F.load (F.from (F.fromText F.toml toml)) >>= either (fail . Text.unpack . F.renderErrors) pure
    pure $ case F.extract @Settings loaded of
        Left errs -> F.renderErrors errs
        Right _ -> "no errors"

-- end snippet

-- snippet: service-explain
explain :: F.Figment -> IO Text
explain fig = do
    loaded <- F.load fig >>= either (fail . Text.unpack . F.renderErrors) pure
    pure (Report.renderSources loaded)

-- end snippet

-- snippet: service-reload
startSettings :: F.Figment -> IO (Runtime.Runtime Settings)
startSettings fig =
    either (fail . Text.unpack . F.renderErrors) pure =<< Runtime.startRuntime fig F.extract

refresh :: Runtime.Runtime Settings -> IO Text
refresh rt = do
    outcome <- Runtime.reload rt
    pure $ case outcome of
        Left errs -> "keeping the previous configuration:\n" <> F.renderErrors errs
        Right version -> "configuration is at version " <> Text.pack (show version)

-- end snippet

-- snippet: service-schema
instance Schema.HasSchema Level
instance Schema.HasSchema Database
instance Schema.HasSchema Settings

settingsSchema :: Schema.Schema
settingsSchema =
    either (error . show) id $
        Schema.annotate
            [ ("port", Schema.doc "TCP port to listen on" <> Schema.range 1 65535)
            , ("db.url", Schema.doc "Database connection string")
            , ("token", Schema.doc "Bearer token for the admin endpoints")
            ]
            (Schema.schemaFor @Settings)

-- end snippet

-- snippet: cookbook-kubernetes
kubernetes :: FilePath -> FilePath -> F.Figment
kubernetes configMap secrets =
    F.new
        & F.merge (F.required (F.fileExact F.toml (configMap <> "/config.toml")))
        & F.merge (Directory.directory secrets & Directory.split "__")
        & F.merge (F.prefixed "APP_" & Env.split "__")

-- end snippet

-- snippet: cookbook-docker
dockerSecrets :: F.Figment
dockerSecrets = F.from (Directory.directory "/run/secrets")

-- end snippet

-- snippet: cookbook-systemd
systemd :: IO F.Figment
systemd = do
    dir <- lookupEnv "CREDENTIALS_DIRECTORY"
    pure (maybe mempty (F.from . Directory.directory) dir)

-- end snippet

-- snippet: cookbook-library
libraryFigment :: F.Figment
libraryFigment =
    F.new
        & F.merge (F.defaults (Aeson.object ["workers" .= (4 :: Int)]))
        & F.merge (F.prefixed "MYLIB_")

applicationFigment :: F.Figment
applicationFigment = libraryFigment <> F.from (F.file F.toml "MyApp.toml")

-- end snippet

-- snippet: trouble-lossy
lenient :: F.Figment -> IO (Either F.ConfigErrors Settings)
lenient fig = (>>= F.extractLossy) <$> F.load fig

-- end snippet
