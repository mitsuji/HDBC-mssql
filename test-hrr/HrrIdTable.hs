{-# LANGUAGE TemplateHaskell, MultiParamTypeClasses, FlexibleInstances, DeriveGeneric, DataKinds #-}
-- | A table with an IDENTITY key (inserted without it).
module HrrIdTable where

import Data.Int (Int32)
import GHC.Generics (Generic)
import Database.HDBC.Query.TH (defineTableDefault)
import Database.Relational.Schema.SQLServer (config)

$(defineTableDefault config "dbo" "hrr_u"
    [ ("id", [t| Int32 |])
    , ("name", [t| String |])
    ]
    [''Show, ''Eq, ''Generic] [0] (Just 0))
