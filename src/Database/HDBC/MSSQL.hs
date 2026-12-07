-- | Microsoft SQL Server driver for HDBC, built on mssql-simple (no ODBC).
--
-- > import Database.HDBC
-- > import Database.HDBC.MSSQL
-- >
-- > main :: IO ()
-- > main = do
-- >   conn <- connectMSSQL defaultConnectSettings
-- >             { csHost = "localhost"
-- >             , csDatabase = "mydb"
-- >             , csAuthentication = SqlPassword "sa" "password"
-- >             }
-- >   _ <- run conn "INSERT INTO customers (name) VALUES (?)" [toSql "Alice"]
-- >   commit conn
-- >   rows <- quickQuery' conn "SELECT id, name FROM customers WHERE id > ?" [toSql (0 :: Int)]
-- >   print rows
-- >   disconnect conn
--
-- Statements without parameters are sent as SQL batches; with parameters,
-- the placeholders (@?@) become @\@P1@, @\@P2@, ... of @sp_executesql@.
-- Note that a temporary table (@#t@) created in @sp_executesql@ is dropped
-- at its end: create it without parameters.
--
-- The whole response of a statement is read when it is executed; the rows
-- of its first result set are returned by 'Database.HDBC.fetchRow'.
--
-- Values:
--
-- * @nvarchar@, @nchar@, @ntext@ and @xml@ columns are 'Database.HDBC.SqlString';
--   @varchar@, @char@ and @text@ are 'Database.HDBC.SqlByteString' (the bytes
--   in the code page of the collation; 'Database.HDBC.fromSql' to 'String'
--   decodes them as UTF-8).
-- * @decimal@, @numeric@ and @money@ are 'Database.HDBC.SqlRational';
--   @datetime@ and @datetime2@ are 'Database.HDBC.SqlLocalTime';
--   @datetimeoffset@ is 'Database.HDBC.SqlZonedTime'; @uniqueidentifier@ is
--   a 'Database.HDBC.SqlString'.
-- * 'Database.HDBC.SqlNull' is sent as a NULL @nvarchar@, which the server
--   converts to the type of the column, except to @binary@ / @varbinary@:
--   write @CONVERT(varbinary(max), ?)@ there.
module Database.HDBC.MSSQL
  ( -- * Connection
    Connection
  , connectMSSQL
  , rawConnection
  , driverName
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

import Database.HDBC.MSSQL.Internal.Connection
