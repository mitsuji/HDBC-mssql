{-# LANGUAGE CPP #-}
#if !MIN_VERSION_mssql_simple(0,7,2)
-- no streams with this version of mssql-simple
{-# OPTIONS_GHC -Wno-overlapping-patterns #-}
#endif
-- | The HDBC connection and statements.
module Database.HDBC.MSSQL.Internal.Connection
  ( Connection
  , connectMSSQL
  , rawConnection
  , withRawConnection
  , driverName
  ) where

import Control.Concurrent.MVar
import Control.Exception (mask, mask_, onException, throwIO)
import Control.Monad (void, unless)

import Database.HDBC (IConnection (..), SqlValue (..), fromSql, fetchAllRows')
import Database.HDBC.ColTypes (SqlColDesc)
import Database.HDBC.Statement (Statement (..))
import qualified Database.MSSQLServer.Connection as MSSQL
import Database.Tds.Message (MetaColumnData (..), RawBytes)

import Database.HDBC.MSSQL.Internal.Placeholder (convertPlaceholders)
import Database.HDBC.MSSQL.Internal.Response
import Database.HDBC.MSSQL.Internal.Stream
import Database.HDBC.MSSQL.Internal.Value (fromColumn, describeColumn)


-- | A connection to SQL Server.
data Connection = Connection
  { connRaw        :: !MSSQL.Connection
  , connSettings   :: !MSSQL.ConnectSettings
  , connServerVer  :: !String
  , connActive     :: !(MVar (Maybe Active))
    -- ^ the statement whose result set is being streamed, if any; also the
    -- lock of the requests of this driver
  }

-- | A statement whose result set is being streamed: the response must be
-- read (or cancelled) before the next request.
data Active = Active
  { activeSuspend :: IO ()  -- ^ read the rest of the rows into the statement
  , activeAbort   :: IO ()  -- ^ cancel the request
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
    Connection c settings v <$> newMVar Nothing
  where
    fromColumnOf r rb = case respColumns r of
      Just [MetaColumnData _ _ ti _ _] -> fromColumn ti rb
      _ -> SqlNull

-- | The connection of mssql-simple, e.g. to use its API (table-valued
-- parameters, stored procedures with output parameters) in the same
-- session and transaction.
--
-- The result set of a statement may still be being read from the
-- connection (it is streamed as it is fetched): fetch its rows or 'finish'
-- the statement first, or use 'withRawConnection'.
rawConnection :: Connection -> MSSQL.Connection
rawConnection = connRaw

-- | Use the connection of mssql-simple (see 'rawConnection'), after the rows
-- of a statement still being streamed, if any, are read into memory. The
-- statements of this driver wait until the action returns.
withRawConnection :: Connection -> (MSSQL.Connection -> IO a) -> IO a
withRawConnection c act = withConn c (act (connRaw c))

-- | Run a request of the driver: the result set being streamed, if any, is
-- read first.
withConn :: Connection -> IO a -> IO a
withConn c act = modifyMVar (connActive c) $ \a -> do
  mapM_ activeSuspend a
  r <- act
  return (Nothing, r)

runChecked :: MSSQL.Connection -> String -> IO ()
runChecked c stmt = request c stmt [] >>= throwErrors

instance IConnection Connection where
  disconnect c = modifyMVar_ (connActive c) $ \a -> do
    mapM_ activeAbort a
    MSSQL.close (connRaw c)
    return Nothing
  commit c = withConn c $ runChecked (connRaw c) "IF @@TRANCOUNT > 0 COMMIT TRANSACTION"
  rollback c = withConn c $ runChecked (connRaw c) "IF @@TRANCOUNT > 0 ROLLBACK TRANSACTION"
  runRaw c stmt = withConn c $ runChecked (connRaw c) stmt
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
  rows <- fetchAllRows' st
  finish st
  return rows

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

-- | The result of the last execution of a statement: the columns of its
-- result set (kept after the rows are fetched) and the rows.
data State = State ![MetaColumnData] !Rows

data Rows
  = NoRows
  | InMemory ![[RawBytes]] !End  -- ^ and the errors of the request, thrown after the rows
  | Streaming !Stream

-- | Take the state, end its stream and put the new state; on an exception
-- (the stream is over anyway) the rows are gone.
endWith :: MVar State -> (State -> IO (State, a)) -> IO a
endWith ref f = mask $ \restore -> do
  s@(State cols _) <- takeMVar ref
  (s', r) <- restore (f s) `onException` putMVar ref (State cols NoRows)
  putMVar ref s'
  return r

newStatement :: Connection -> String -> IO Statement
newStatement conn stmt = do
  ref <- newMVar (State [] NoRows)
  let (stmt', nParams) = convertPlaceholders stmt

      exec ps = do
        unless (length ps == nParams) $
          driverError $ "expected " ++ show nParams ++ " parameter(s), got " ++ show (length ps)
                        ++ ": " ++ stmt
        run' stmt' ps

      run' s ps = do
        -- the previous result set of this statement
        fin
        modifyMVar (connActive conn) $ \a -> do
          mapM_ activeSuspend a
          modifyMVar_ ref (\(State _ _) -> return (State [] NoRows))
          mask_ $ do
            r <- start (connRaw conn) s ps
            case r of
              NoResultSet n -> return (Nothing, n)
              ResultSet cols (Buffered rows) -> do
                modifyMVar_ ref (const (return (State cols (InMemory rows Nothing))))
                return (Nothing, 0)
              ResultSet cols (Streamed str) -> do
                modifyMVar_ ref (const (return (State cols (Streaming str))))
                return (Just (Active (suspend str) (cancel str)), 0)

      -- read the rest of the rows into memory, when the connection is
      -- needed by another request (once: the stream may be over by now)
      suspend str = endWith ref $ \st@(State cols rows) -> case rows of
        Streaming s | s == str -> do
          (rs, e) <- rest s
          return (State cols (InMemory rs e), ())
        _ -> return (st, ())

      cancel str = endWith ref $ \st@(State cols rows) -> case rows of
        Streaming s | s == str -> do
          _ <- abort s
          return (State cols NoRows, ())
        _ -> return (st, ())

      fin = do
        e <- endWith ref $ \(State cols rows) -> case rows of
          Streaming s -> (,) (State cols NoRows) <$> drain s
          InMemory _ e -> return (State cols NoRows, e)
          NoRows -> return (State cols NoRows, Nothing)
        maybe (return ()) throwIO e

      fetch = do
        r <- modifyMVar ref $ \st@(State cols rows) -> case rows of
          NoRows -> return (st, Right Nothing)
          InMemory (row : rs) e -> return (State cols (InMemory rs e), Right (Just (cols, row)))
          InMemory [] e -> return (State cols NoRows, maybe (Right Nothing) Left e)
          Streaming s -> do
            m <- next s
            return $ case m of
              Right row -> (st, Right (Just (cols, row)))
              Left e -> (State cols NoRows, maybe (Right Nothing) Left e)
        case r of
          Left e -> throwIO e
          Right Nothing -> return Nothing
          Right (Just (cols, row)) ->
            return $! Just $! forceList (zipWith (\(MetaColumnData _ _ ti _ _) rb -> fromColumn ti rb) cols row)

      describe :: IO [(String, SqlColDesc)]
      describe = do
        State cols _ <- readMVar ref
        return (map describeColumn cols)

  return Statement
    { execute = exec
    , executeRaw = void (run' stmt [])
    , executeMany = mapM_ exec
    , finish = fin
    , fetchRow = fetch
    , getColumnNames = map fst <$> describe
    , originalQuery = stmt
    , describeResult = describe
    }
  where
    -- the values are converted when the row is fetched
    forceList xs = foldr seq xs xs
