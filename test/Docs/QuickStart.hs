-- snippet: quickstart
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- end snippet

{- | The README's quick start, compiled. The README block is copied from
the marked regions of this file by @scripts/sync-docs.py@, and the test
suite fails if the two differ.
-}
module Docs.QuickStart (main, Config (..), figment) where

-- snippet: quickstart

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Function ((&))
import Data.Text (Text)
import GHC.Generics (Generic)

import Figment qualified as F

data Config = Config
    { name :: Text
    , port :: Int
    , debug :: Bool
    }
    deriving stock (Show, Generic)
    deriving anyclass (F.FromConfig)

figment :: F.Figment
figment =
    F.new
        & F.merge (F.defaults (Aeson.object ["port" .= (8080 :: Int), "debug" .= False]))
        & F.merge (F.file F.toml "App.toml") -- optional; searched for upwards
        & F.merge (F.prefixed "APP_") -- APP_PORT=9000, APP_DEBUG=true

main :: IO ()
main = F.loadExtractOrThrow @Config figment >>= print

-- end snippet
