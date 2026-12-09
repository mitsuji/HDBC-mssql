{-# LANGUAGE TemplateHaskell, MultiParamTypeClasses, FlexibleInstances, DeriveGeneric, DataKinds #-}
-- | A table defined without a database at compile time (the columns are
-- given), with the SQL Server configuration of HRR.
module HrrTable where

import Data.Int (Int32)
import GHC.Generics (Generic)
import Database.HDBC.Query.TH (defineTableDefault)
import Database.Relational.Schema.SQLServer (config)

$(defineTableDefault config "dbo" "hrr_t"
    [ ("id", [t| Int32 |])
    , ("name", [t| String |])
    , ("note", [t| Maybe String |])
    , ("amount", [t| Double |])
    ]
    [''Show, ''Eq, ''Generic] [0] (Just 0))

