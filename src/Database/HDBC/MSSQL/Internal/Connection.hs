{-# LANGUAGE CPP #-}
-- | The HDBC connection and statements.
module Database.HDBC.MSSQL.Internal.Connection
  ( Connection
  , connectMSSQL
  , rawConnection
  , driverName
  ) where

import Control.Exception (onException)
import Control.Monad (void, unless)
import Data.IORef

import Database.HDBC (IConnection (..), SqlValue (..), fromSql, fetchAllRows')
import Database.HDBC.ColTypes (SqlColDesc)
import Database.HDBC.Statement (Statement (..))
import qualified Database.MSSQLServer.Connection as MSSQL
import Database.Tds.Message (MetaColumnData (..), RawBytes)

import Database.HDBC.MSSQL.Internal.Placeholder (convertPlaceholders)
import Database.HDBC.MSSQL.Internal.Response
import Database.HDBC.MSSQL.Internal.Value (fromColumn, describeColumn)


-- | A connection to SQL Server.
data Connection = Connection
  { connRaw        :: !MSSQL.Connection
  , connSettings   :: !MSSQL.ConnectSettings
  , connServerVer  :: !String
  }

-- | The name of this driver ('hdbcDriverName').
driverName :: String
driverName = "mssql"

-- | Connect with the settings of mssql-simple.
--
-- As HDBC requires, the connection is not in autocommit mode: a transaction
-- starts with the first statement (@SET IMPLICIT_TRANSACTIONS ON@) and
-- lasts until 'commit' or 'rollback'. Disconnecting rolls back what is not
-- committed.
connectMSSQL :: MSSQL.ConnectSettings -> IO Connection
connectMSSQL settings = do
  c <- MSSQL.connectWith settings
  flip onException (MSSQL.close c) $ do
    ver <- request c "SELECT CAST(SERVERPROPERTY('ProductVersion') AS nvarchar(128))" []
    throwErrors ver
    let v = case respRows ver of
              [[rb]] -> fromSql (fromColumnOf ver rb)
              _ -> ""
    runChecked c "SET IMPLICIT_TRANSACTIONS ON"
    return (Connection c settings v)
  where
    fromColumnOf r rb = case respColumns r of
      Just [MetaColumnData _ _ ti _ _] -> fromColumn ti rb
      _ -> SqlNull

-- | The connection of mssql-simple, e.g. to use its API (table-valued
-- parameters, stored procedures with output parameters) in the same
-- session and transaction.
rawConnection :: Connection -> MSSQL.Connection
rawConnection = connRaw

runChecked :: MSSQL.Connection -> String -> IO ()
runChecked c stmt = request c stmt [] >>= throwErrors

instance IConnection Connection where
  disconnect = MSSQL.close . connRaw
  commit c = runChecked (connRaw c) "IF @@TRANCOUNT > 0 COMMIT TRANSACTION"
  rollback c = runChecked (connRaw c) "IF @@TRANCOUNT > 0 ROLLBACK TRANSACTION"
  runRaw c = runChecked (connRaw c)
  run c stmt ps = do
    st <- prepare c stmt
    n <- execute st ps
    finish st
    return n
  prepare = newStatement
  clone c = connectMSSQL (connSettings c)
  hdbcDriverName _ = driverName
  hdbcClientVer _ = CURRENT_PACKAGE_VERSION
  proxiedClientName = hdbcDriverName
  proxiedClientVer = hdbcClientVer
  dbServerVer = connServerVer
  dbTransactionSupport _ = True
  getTables c = do
    rows <- query c tablesQuery []
    return [ fromSql v | v : _ <- rows ]
  describeTable c name = do
    rows <- query c resolveQuery [SqlString name]
    case rows of
      [[SqlNull]] -> driverError ("describeTable: no such table: " ++ name)
      [[v]] -> do
        st <- prepare c ("SELECT * FROM " ++ fromSql v ++ " WHERE 1 = 0")
        _ <- execute st []
        d <- describeResult st
        finish st
        return d
      _ -> driverError ("describeTable: unexpected result for " ++ name)

query :: Connection -> String -> [SqlValue] -> IO [[SqlValue]]
query c stmt ps = do
  st <- prepare c stmt
  _ <- execute st ps
  fetchAllRows' st

-- | The user tables of every schema: the name alone in the default schema
-- of the user, @schema.name@ in the others.
tablesQuery :: String
tablesQuery = unwords
  [ "SELECT CASE WHEN s.name = SCHEMA_NAME() THEN t.name ELSE s.name + N'.' + t.name END AS name"
  , "FROM sys.tables t JOIN sys.schemas s ON t.schema_id = s.schema_id"
  , "WHERE t.is_ms_shipped = 0 ORDER BY s.name, t.name"
  ]

-- | The quoted name of a table or view (@[schema].[name]@, @[#temp]@), NULL
-- when there is none: the name is not put in a statement as it is.
resolveQuery :: String
resolveQuery = unwords
  [ "DECLARE @n nvarchar(4000) = ?;"
  , "SELECT CASE WHEN LEFT(@n, 1) = N'#'"
  , "THEN CASE WHEN OBJECT_ID(N'tempdb..' + @n) IS NOT NULL THEN QUOTENAME(@n) END"
  , "ELSE QUOTENAME(OBJECT_SCHEMA_NAME(OBJECT_ID(@n))) + N'.' + QUOTENAME(OBJECT_NAME(OBJECT_ID(@n))) END"
  ]

-- | The result of the last execution of a statement.
data Result = Result ![MetaColumnData] ![[RawBytes]]

newStatement :: Connection -> String -> IO Statement
newStatement conn stmt = do
  ref <- newIORef (Result [] [])
  let (stmt', nParams) = convertPlaceholders stmt

      exec ps = do
        unless (length ps == nParams) $
          driverError $ "expected " ++ show nParams ++ " parameter(s), got " ++ show (length ps)
                        ++ ": " ++ stmt
        run' stmt' ps

      run' s ps = do
        writeIORef ref (Result [] [])
        r <- request (connRaw conn) s ps
        throwErrors r
        case respColumns r of
          Just cols -> do
            writeIORef ref (Result cols (respRows r))
            return 0
          Nothing -> return (respRowCount r)

      fetch = do
        m <- atomicModifyIORef' ref $ \res@(Result cols rows) -> case rows of
          [] -> (res, Nothing)
          row : rest -> (Result cols rest, Just (cols, row))
        case m of
          Nothing -> return Nothing
          Just (cols, row) ->
            return $! Just $! forceList (zipWith (\(MetaColumnData _ _ ti _ _) rb -> fromColumn ti rb) cols row)

      describe :: IO [(String, SqlColDesc)]
      describe = do
        Result cols _ <- readIORef ref
        return (map describeColumn cols)

  return Statement
    { execute = exec
    , executeRaw = void (run' stmt [])
    , executeMany = mapM_ exec
    , finish = modifyIORef' ref (\(Result cols _) -> Result cols [])
    , fetchRow = fetch
    , getColumnNames = map fst <$> describe
    , originalQuery = stmt
    , describeResult = describe
    }
  where
    -- the values are converted when the row is fetched
    forceList xs = foldr seq xs xs
