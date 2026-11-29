{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- Must fail: an empty data type cannot be decoded.
module EmptyType where

import Figment (FromConfig)
import GHC.Generics (Generic)

data Never
    deriving stock (Generic)
    deriving anyclass (FromConfig)
