-- | The README's schema example, compiled.
module Docs.Schema (appSchema, App (..), Db (..)) where

import Data.Text (Text)
import GHC.Generics (Generic)

-- snippet: schema
import Figment.Schema

data Db = Db {url :: Text, poolSize :: Int} deriving stock (Generic)
data App = App {host :: Text, port :: Int, db :: Db} deriving stock (Generic)
instance HasSchema Db
instance HasSchema App

appSchema :: Schema
appSchema =
    either (error . show) id $
        annotate
            [ ("port", doc "TCP port to listen on" <> range 1 65535)
            , ("db.url", doc "Connection string")
            ]
            (schemaFor @App)

-- end snippet
