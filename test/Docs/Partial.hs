{-# LANGUAGE TypeFamilies #-}

-- | The README's partial-configuration example, compiled.
module Docs.Partial (ServerF (..), Server, serverDefaults, missing) where

import Data.Text (Text)
import GHC.Generics (Generic)

import Figment qualified as F

-- snippet: partial
data ServerF f = Server
    { host :: F.Field f Text
    , listen :: F.Field f Int
    , workers :: F.Field f Int
    }
    deriving stock (Generic)

instance F.Partial ServerF

type Server = ServerF F.Identity -- ordinary fields: host :: Text

serverDefaults :: ServerF Maybe
serverDefaults = (F.emptyPartial @ServerF){listen = Just 8080, workers = Just 4}

-- given a loaded configuration `loaded :: F.Loaded`, every missing field
-- is reported at once, each with the env var, CLI flag, or file key
-- that would have set it:
--
--   F.extractPartial serverDefaults loaded :: Either F.ConfigErrors Server
-- end snippet

-- | The call the comment above describes.
missing :: F.Loaded -> Either F.ConfigErrors Server
missing = F.extractPartial serverDefaults
