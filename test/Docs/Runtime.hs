-- | The README's reload example, compiled.
module Docs.Runtime (demo) where

import Control.Exception (throwIO)

import Docs.QuickStart (Config, figment)
import Figment qualified as F

-- snippet: runtime
import Figment.Runtime

-- end snippet

-- | Not run by the tests (it would wait for a change); it must compile.
demo :: IO ()
demo = do
    -- snippet: runtime

    rt <- either throwIO pure =<< startRuntime figment (F.extract @Config)
    cfg <- snapshotValue <$> snapshot rt -- never blocks
    _ <- reload rt -- Left errs: old config kept
    s1 <- awaitChange rt 1 -- blocks until the version exceeds 1
    -- end snippet
    print (cfg, snapshotValue s1)
