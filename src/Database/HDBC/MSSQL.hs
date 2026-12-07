-- | Microsoft SQL Server driver for HDBC, built on mssql-simple (no ODBC).
--
-- Work in progress: the HDBC connection ('Database.HDBC.IConnection') comes
-- in the next version. The connection settings are those of mssql-simple.
module Database.HDBC.MSSQL
  ( driverName
    -- * Connection settings (from mssql-simple)
  , ConnectSettings (..)
  , defaultConnectSettings
  , Authentication (..)
  , Encrypt (..)
  ) where

import Database.MSSQLServer.Connection ( ConnectSettings (..)
                                       , defaultConnectSettings
                                       , Authentication (..)
                                       , Encrypt (..)
                                       )

-- | The name of this driver ('Database.HDBC.hdbcDriverName').
driverName :: String
driverName = "mssql"
