{-# LANGUAGE BangPatterns #-}
-- | Requests and their responses, read whole: the first result set, the
-- number of rows affected and the errors (for the requests of the driver
-- itself: the server version, transactions, 'Database.HDBC.runRaw').
module Database.HDBC.MSSQL.Internal.Response
  ( Response (..)
  , request
  , summarize
  , throwErrors
  , sqlError
  , timeoutError
  , driverError
  ) where

import Control.Applicative (many)
import Control.Exception (handle, throwIO)
import Control.Monad.Trans.Class (lift)
import Data.Bits ((.&.))
import Data.List (intercalate)
import qualified Data.Text as T

import Database.HDBC (SqlError (..), SqlValue)
import qualified Database.MSSQLServer.Connection as MSSQL
import Database.MSSQLServer.Query (ResultSet (..), RpcResponseSet (..), RpcQuerySet (..), sql, rpc)
import Database.MSSQLServer.Query.Param (executeSqlRequest)
import Database.MSSQLServer.Query.TokenStreamParser (item)
import Database.Tds.Message

import Database.HDBC.MSSQL.Internal.Value (toParam)


-- | A response, read whole.
data Response = Response
  { respColumns  :: !(Maybe [MetaColumnData])  -- ^ of the first result set
  , respRows     :: ![[RawBytes]]               -- ^ of the first result set
  , respRowCount :: !Integer                    -- ^ rows affected (sum of the DONE counts)
  , respErrors   :: ![Info]
  }

-- | Every token of a response.
newtype Tokens = Tokens [TokenStream]

instance ResultSet Tokens where
  resultSetParser = lift (Tokens <$> many item)

instance RpcResponseSet Tokens where
  rpcResponseSetParser = Tokens <$> many item

newtype Rpc = Rpc RpcRequest

instance RpcQuerySet Rpc where
  toRpcRequest (Rpc r) = r

-- | Run a statement: a SQL batch without parameters, @sp_executesql@ with
-- the parameters @\@P1@, @\@P2@, ... otherwise.
request :: MSSQL.Connection -> String -> [SqlValue] -> IO Response
request conn stmt ps = handle (\MSSQL.ResponseTimeout -> throwIO timeoutError) (request' conn stmt ps)

request' :: MSSQL.Connection -> String -> [SqlValue] -> IO Response
request' conn stmt [] = do
  Tokens ts <- sql conn (T.pack stmt)
  return (summarize ts)
request' conn stmt ps = do
  Tokens ts <- rpc conn (Rpc (executeSqlRequest (T.pack stmt) (zipWith toParam [1 ..] ps)))
  return (summarize ts)

-- | The first result set, the row count and the errors of a response.
summarize :: [TokenStream] -> Response
summarize = go Nothing False [] 0 []
  where
    -- columns, reading the first result set, rows (reversed), count, errors (reversed)
    go cols _ rows !n errs [] = Response cols (reverse rows) n (reverse errs)
    go cols reading rows !n errs (t : ts) = case t of
      TSColMetaData (Just (ColMetaData mcds)) -> case cols of
        Nothing -> go (Just mcds) True rows n errs ts
        Just _ -> go cols False rows n errs ts
      TSRow rcds | reading -> go cols reading (map rawBytes rcds : rows) n errs ts
      TSError i -> go cols reading rows n (i : errs) ts
      TSDone d -> go cols False rows (n + count d) errs ts
      TSDoneInProc d -> go cols False rows (n + count d) errs ts
      _ -> go cols reading rows n errs ts

    rawBytes (RCDOrdinal rb) = rb
    rawBytes (RCDLarge _ _ rb) = rb

    -- DONE_COUNT: the count is valid
    count (Done st _ c) | st .&. 0x10 /= 0 = toInteger c
                        | otherwise = 0

-- | Throw the errors of a response, if any, as one 'SqlError'.
throwErrors :: Response -> IO ()
throwErrors r = case respErrors r of
  [] -> return ()
  errs -> throwIO (sqlError errs)

-- | The command timeout ('MSSQL.csCommandTimeout') as a 'SqlError': the
-- request was cancelled. 'seNativeError' is -2 (as in ADO.NET), 'seState'
-- HYT00 (as in ODBC).
timeoutError :: SqlError
timeoutError = SqlError
  { seState = "HYT00"
  , seNativeError = -2
  , seErrorMsg = "command timeout: the request was cancelled"
  }

-- | The errors of a response as a 'SqlError': the number of the first one
-- and every message. There is no SQLSTATE in TDS ('seState' is empty).
sqlError :: [Info] -> SqlError
sqlError errs = SqlError
  { seState = ""
  , seNativeError = case errs of
      Info n _ _ _ _ _ _ : _ -> fromIntegral n
      [] -> -1
  , seErrorMsg = intercalate "\n" [ T.unpack m | Info _ _ _ m _ _ _ <- errs ]
  }

-- | An error of this driver (not of the server).
driverError :: String -> IO a
driverError m = throwIO (SqlError "" (-1) m)
