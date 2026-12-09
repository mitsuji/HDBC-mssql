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
-- Or with a connection string of ADO.NET or ODBC ('connectMSSQLString').
--
-- The rows of the first result set of a statement are returned by
-- 'Database.HDBC.fetchRow'. They are streamed: read from the connection
-- as they are fetched (bounded memory),
-- and the errors of the statement (also of the statements after the
-- result set in a batch) are thrown when the last row has been fetched or
-- by 'Database.HDBC.finish'. When another statement runs on the
-- connection meanwhile, the rest of the rows is read into memory first;
-- 'Database.HDBC.finish' reads and discards them (the rest of a batch
-- still runs).
--
-- Values:
--
-- * @nvarchar@, @nchar@, @ntext@ and @xml@ columns are 'Database.HDBC.SqlString';
--   so are @varchar@, @char@ and @text@, decoded from the code page of their
--   collation (e.g. CP932 for @Japanese_CI_AS@, UTF-8 for the @_UTF8@
--   collations; invalid bytes become U+FFFD). They are
--   'Database.HDBC.SqlByteString' (the bytes) when the code page is not
--   available on the system (GHC uses iconv on POSIX systems).
-- * @decimal@, @numeric@ and @money@ are 'Database.HDBC.SqlRational';
--   @datetime@ and @datetime2@ are 'Database.HDBC.SqlLocalTime';
--   @datetimeoffset@ is 'Database.HDBC.SqlZonedTime'; @uniqueidentifier@ is
--   a 'Database.HDBC.SqlString'. @datetime@ is exact (in 1\/300 s: .997 is
--   0.99666...), truncated to picoseconds.
-- * 'Database.HDBC.SqlNull' is sent as a NULL @nvarchar@, which the server
--   converts to the type of the column, except to @binary@ / @varbinary@:
--   write @CONVERT(varbinary(max), ?)@ there.
--
-- The value generated for an @IDENTITY@ column by an @INSERT@ is returned by
-- 'lastInsertId' when the connection is made with 'optLastInsertId' (e.g.
-- after an @INSERT@ made by HRR (relational-query-HDBC), which cannot add
-- @OUTPUT INSERTED.id@ to it):
--
-- > conn <- connectMSSQLWith defaultOptions { optLastInsertId = True } settings
-- > _ <- run conn "INSERT INTO customers (name) VALUES (?)" [toSql "Alice"]
-- > Just i <- lastInsertId conn
--
-- Transactions: as HDBC requires, a transaction starts with the first
-- statement and lasts until 'Database.HDBC.commit' or
-- 'Database.HDBC.rollback', also after a @SELECT@ of a table alone: commit it before a
-- pooled connection is given back. With 'optAutoCommit', each statement is
-- committed when it ends (as in mssql-simple, ADO.NET, ODBC), and
-- 'inTransaction' (or 'beginTransaction') runs several in one transaction:
--
-- > conn <- connectMSSQLWith defaultOptions { optAutoCommit = True } settings
-- > rows <- quickQuery' conn "SELECT id FROM customers" []   -- no transaction left open
-- > inTransaction conn $ \c -> do
-- >   _ <- run c "UPDATE accounts SET balance = balance - ? WHERE id = ?" [toSql amount, toSql from]
-- >   run c "UPDATE accounts SET balance = balance + ? WHERE id = ?" [toSql amount, toSql to]
--
-- Errors are 'Database.HDBC.SqlError's: 'seNativeError' is the error number
-- of SQL Server ('seState' is empty: there is no SQLSTATE), -1 for the
-- errors of the driver, and -2 for the command timeout
-- ('csCommandTimeout'; 'seState' HYT00), which cancels the request (the
-- connection stays usable).
module Database.HDBC.MSSQL
  ( -- * Connection
    Connection
  , connectMSSQL
  , connectMSSQLString
  , connectMSSQLWith
  , Options
  , optLastInsertId
  , optAutoCommit
  , defaultOptions
  , lastInsertId
    -- * Transactions
  , beginTransaction
  , inTransaction
  , parseConnectionString
  , rawConnection
  , withRawConnection
  , driverName
    -- * Connection settings (from mssql-simple)
  , ConnectSettings (..)
  , defaultConnectSettings
  , Authentication (..)
  , Encrypt (..)
  , ApplicationIntent (..)
  ) where

import Database.MSSQLServer.Connection ( ConnectSettings (..)
                                       , defaultConnectSettings
                                       , Authentication (..)
                                       , Encrypt (..)
                                       , ApplicationIntent (..)
                                       )

import Control.Exception (throwIO)
import Database.HDBC (SqlError (..))

import Database.HDBC.MSSQL.Internal.Connection
import Database.HDBC.MSSQL.Internal.ConnectionString

-- | Connect with a connection string ('parseConnectionString'); an invalid
-- one is a 'SqlError' with 'seNativeError' -1.
--
-- > conn <- connectMSSQLString "Server=localhost,1433;Database=mydb;User Id=sa;Password=secret;TrustServerCertificate=True"
connectMSSQLString :: String -> IO Connection
connectMSSQLString s = case parseConnectionString s of
  Left e -> throwIO (SqlError "" (-1) ("invalid connection string: " ++ e))
  Right settings -> connectMSSQL settings
