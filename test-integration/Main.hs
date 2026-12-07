{-# LANGUAGE OverloadedStrings #-}

-- | Tests against a real SQL Server. Settings from the environment:
-- MSSQL_HOST (skipped when unset), MSSQL_PORT, MSSQL_USER, MSSQL_PASSWORD,
-- MSSQL_DATABASE, MSSQL_CA_FILE (validate the server certificate with this CA;
-- otherwise the certificate is trusted).
module Main (main) where

import Control.Exception (bracket)
import qualified Data.ByteString as B
import Data.Int (Int32)
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe, isNothing)
import Data.Time
import System.Environment (lookupEnv)
import System.Exit (exitSuccess)
import Test.Hspec

import Database.HDBC
import Database.HDBC.MSSQL
import Database.MSSQLServer.Query (Only (..))
import qualified Database.MSSQLServer.Query as Q

main :: IO ()
main = do
  mhost <- lookupEnv "MSSQL_HOST"
  case mhost of
    Nothing -> putStrLn "MSSQL_HOST is not set; skipping integration tests" >> exitSuccess
    Just host -> do
      port <- maybe 1433 read <$> lookupEnv "MSSQL_PORT"
      user <- fromMaybe "sa" <$> lookupEnv "MSSQL_USER"
      pass <- fromMaybe "" <$> lookupEnv "MSSQL_PASSWORD"
      db   <- fromMaybe "master" <$> lookupEnv "MSSQL_DATABASE"
      caFile <- lookupEnv "MSSQL_CA_FILE"
      let settings = defaultConnectSettings
            { csHost = host
            , csPort = port
            , csDatabase = db
            , csAuthentication = SqlPassword user pass
            , csCAFile = caFile
            , csTrustServerCertificate = isNothing caFile
            }
      hspec $ spec settings

withConn :: ConnectSettings -> (Connection -> IO a) -> IO a
withConn settings = bracket (connectMSSQL settings) disconnect

-- | Run with a fresh temporary table #t (created without parameters, so
-- that it lives until the end of the session).
withTable :: ConnectSettings -> String -> (Connection -> IO a) -> IO a
withTable settings cols act = withConn settings $ \c -> do
  runRaw c ("CREATE TABLE #t (" ++ cols ++ ")")
  act c

-- | Run with a fresh table dbo.<name> (committed), dropped afterwards.
withDboTable :: ConnectSettings -> String -> String -> (Connection -> IO a) -> IO a
withDboTable settings name cols act = withConn settings $ \c -> do
  let t = "dbo." ++ name
  runRaw c ("IF OBJECT_ID('" ++ t ++ "') IS NOT NULL DROP TABLE " ++ t ++ "; CREATE TABLE " ++ t ++ " (" ++ cols ++ ")")
  commit c
  act c `finally'` (do rollback c; runRaw c ("DROP TABLE " ++ t); commit c)
  where
    finally' a b = do
      r <- a `onSqlError` b
      _ <- b
      return r
    onSqlError a b = catchSql a (\e -> b >> throwSqlError e)

data AuthPair = AuthPair String String

authPair :: Authentication -> AuthPair
authPair (SqlPassword u p) = AuthPair u p
authPair _ = AuthPair "" ""

spec :: ConnectSettings -> Spec
spec settings = do
  describe "connection" $ do
    it "describes the driver and the server" $ withConn settings $ \c -> do
      hdbcDriverName c `shouldBe` "mssql"
      dbTransactionSupport c `shouldBe` True
      dbServerVer c `shouldSatisfy` (\v -> not (null v) && '.' `elem` v)

    it "clones" $ withConn settings $ \c -> do
      c' <- clone c
      r <- quickQuery' c' "SELECT 1" []
      disconnect c'
      r `shouldBe` [[SqlInt32 1]]

    it "connects with a connection string" $ do
      let AuthPair u p = authPair (csAuthentication settings)
          str = "Server=tcp:" ++ csHost settings ++ "," ++ show (csPort settings)
                ++ ";Database=" ++ csDatabase settings ++ ";User Id=" ++ u ++ ";Password={" ++ concatMap (\ch -> if ch == '}' then "}}" else [ch]) p ++ "}"
                ++ ";TrustServerCertificate=" ++ (if csTrustServerCertificate settings then "yes" else "no")
      case parseConnectionString str of
        Left e -> expectationFailure e
        Right cs -> bracket (connectMSSQL cs { csCAFile = csCAFile settings }) disconnect $ \c -> do
          r <- quickQuery' c "SELECT DB_NAME()" []
          r `shouldBe` [[SqlString (csDatabase settings)]]
      connectMSSQLString "Server=host\\instance" `shouldThrow` (\e -> seNativeError e == -1)

  describe "queries" $ do
    it "returns rows with parameters" $ withConn settings $ \c -> do
      r <- quickQuery' c "SELECT ? + 1, ?" [toSql (41 :: Int), toSql ("abc" :: String)]
      r `shouldBe` [[SqlInt64 42, SqlString "abc"]]

    it "returns the column names" $ withConn settings $ \c -> do
      st <- prepare c "SELECT 1 AS a, N'x' AS [b c]"
      _ <- execute st []
      names <- getColumnNames st
      _ <- fetchAllRows' st
      names `shouldBe` ["a", "b c"]

    it "describes the result" $ withConn settings $ \c -> do
      st <- prepare c "SELECT CAST(1 AS int) AS i, CAST(NULL AS nvarchar(10)) AS s, CAST(1.5 AS decimal(9,2)) AS d"
      _ <- execute st []
      d <- describeResult st
      finish st
      map fst d `shouldBe` ["i", "s", "d"]
      map (colType . snd) d `shouldBe` [SqlIntegerT, SqlWVarCharT, SqlDecimalT]
      map (colSize . snd) d `shouldBe` [Just 10, Just 10, Just 9]
      map (colDecDigits . snd) d `shouldBe` [Nothing, Nothing, Just 2]

    it "fetches row by row" $ withConn settings $ \c -> do
      st <- prepare c "SELECT n FROM (VALUES (1), (2), (3)) v(n) ORDER BY n"
      _ <- execute st []
      a <- fetchRow st
      b <- fetchRow st
      finish st
      d <- fetchRow st
      (a, b, d) `shouldBe` (Just [SqlInt32 1], Just [SqlInt32 2], Nothing)

    it "returns the first result set of a batch" $ withConn settings $ \c -> do
      r <- quickQuery' c "SELECT 1; SELECT 2" []
      r `shouldBe` [[SqlInt32 1]]

    it "returns an empty result with its columns" $ withConn settings $ \c -> do
      st <- prepare c "SELECT 1 AS a WHERE 1 = 0"
      _ <- execute st []
      r <- fetchAllRows' st
      names <- getColumnNames st
      (r, names) `shouldBe` ([], ["a"])

    it "leaves ? in literals and comments" $ withConn settings $ \c -> do
      r <- quickQuery' c "SELECT '?' /* ? */, ? -- ?\n" [toSql (1 :: Int)]
      r `shouldBe` [[SqlString "?", SqlInt64 1]]

    it "rejects a wrong number of parameters" $ withConn settings $ \c ->
      quickQuery' c "SELECT ?" [] `shouldThrow` (\e -> seNativeError e == -1)

  describe "values" $ do
    let roundTrip c v = do
          r <- quickQuery' c "SELECT ?" [v]
          case r of
            [[x]] -> return x
            _ -> fail ("unexpected result: " ++ show r)

    it "round-trips through parameters" $ withConn settings $ \c -> do
      let day = fromGregorian 2024 2 29
          tod = TimeOfDay 12 34 56.789
      mapM_ (\(v, expected) -> roundTrip c v >>= (`shouldBe` expected))
        [ (SqlString "日本語 text", SqlString "日本語 text")
        , (SqlString (replicate 5000 'x'), SqlString (replicate 5000 'x'))
        , (SqlByteString (B.pack [0, 1, 255]), SqlByteString (B.pack [0, 1, 255]))
        , (SqlInt32 (-5), SqlInt32 (-5))
        , (SqlInt64 (2 ^ (40 :: Int)), SqlInt64 (2 ^ (40 :: Int)))
        , (SqlInteger (10 ^ (30 :: Int)), SqlRational (10 ^ (30 :: Int)))
        , (SqlWord32 4000000000, SqlInt64 4000000000)
        , (SqlBool True, SqlBool True)
        , (SqlDouble 1.5, SqlDouble 1.5)
        , (SqlRational 12.345, SqlRational 12.345)
        , (SqlLocalDate day, SqlLocalDate day)
        , (SqlLocalTimeOfDay tod, SqlLocalTimeOfDay tod)
        , (SqlLocalTime (LocalTime day tod), SqlLocalTime (LocalTime day tod))
        , (SqlChar 'z', SqlString "z")
        , (SqlNull, SqlNull)
        ]

    it "converts zoned and UTC times" $ withConn settings $ \c -> do
      let zt = ZonedTime (LocalTime (fromGregorian 2024 1 2) (TimeOfDay 3 4 5)) (hoursToTimeZone 9)
      z <- roundTrip c (SqlZonedTime zt)
      zonedTimeToUTC (fromSql z) `shouldBe` zonedTimeToUTC zt
      let ut = UTCTime (fromGregorian 2024 1 2) 3600
      u <- roundTrip c (SqlUTCTime ut)
      u `shouldBe` SqlLocalTime (utcToLocalTime utc ut)

    it "reads the column types" $ withConn settings $ \c -> do
      r <- quickQuery' c (concat
             [ "SELECT CAST(1 AS bit), CAST(2 AS tinyint), CAST(3 AS smallint), CAST(4 AS int), CAST(5 AS bigint)"
             , ", CAST(1.25 AS real), CAST(2.5 AS float), CAST(-12.345 AS decimal(10,3)), CAST(1.5 AS numeric(5,1))"
             , ", CAST(12.3456 AS money), CAST(1.5 AS smallmoney)"
             , ", CAST('abc' AS varchar(10)), CAST('ab' AS char(3)), CAST(N'あい' AS nvarchar(10)), CAST(N'x' AS nchar(2))"
             , ", CAST(0x0102 AS varbinary(10)), CAST(0x01 AS binary(2))"
             , ", CAST('2024-02-29' AS date), CAST('01:02:03.5' AS time(1)), CAST('2024-02-29 01:02:03' AS datetime)"
             , ", CAST('2024-02-29 01:02:03.1234567' AS datetime2), CAST('2024-02-29 01:02:00' AS smalldatetime)"
             , ", CAST('6F9619FF-8B86-D011-B42D-00C04FC964FF' AS uniqueidentifier), CAST(N'<a/>' AS xml)"
             , ", CAST(CAST(7 AS int) AS sql_variant), CAST(NULL AS int)"
             , ", CAST(N'long' AS nvarchar(max)), CAST('long' AS varchar(max)), CAST(0x03 AS varbinary(max))"
             ]) []
      let day = fromGregorian 2024 2 29
      r `shouldBe`
        [[ SqlBool True, SqlInt32 2, SqlInt32 3, SqlInt32 4, SqlInt64 5
         , SqlDouble 1.25, SqlDouble 2.5, SqlRational (-12.345), SqlRational 1.5
         , SqlRational 12.3456, SqlRational 1.5
         , SqlString "abc", SqlString "ab ", SqlString "あい", SqlString "x "
         , SqlByteString (B.pack [1, 2]), SqlByteString (B.pack [1, 0])
         , SqlLocalDate day, SqlLocalTimeOfDay (TimeOfDay 1 2 3.5), SqlLocalTime (LocalTime day (TimeOfDay 1 2 3))
         , SqlLocalTime (LocalTime day (TimeOfDay 1 2 3.1234567)), SqlLocalTime (LocalTime day (TimeOfDay 1 2 0))
         , SqlString "6f9619ff-8b86-d011-b42d-00c04fc964ff", SqlString "<a/>"
         , SqlInt32 7, SqlNull
         , SqlString "long", SqlString "long", SqlByteString (B.pack [3])
         ]]

    it "decodes non-Unicode strings in the code page of the collation" $ withConn settings $ \c -> do
      let collations =
            [ ("SQL_Latin1_General_CP1_CI_AS", "café")           -- SQL collation, 1252
            , ("SQL_Latin1_General_CP850_CI_AS", "café")
            , ("Latin1_General_CI_AS", "café")                   -- Windows collation, 1252
            , ("Japanese_CI_AS", "日本語のテキスト")             -- 932
            , ("Japanese_XJIS_140_CI_AS", "日本語")
            , ("Chinese_PRC_CI_AS", "中文")                      -- 936
            , ("Chinese_Taiwan_Stroke_CI_AS", "中文")            -- 950
            , ("Korean_Wansung_CI_AS", "한국어")                 -- 949
            , ("Cyrillic_General_CI_AS", "Привет")               -- 1251
            , ("Greek_CI_AS", "Γειά")                            -- 1253
            , ("Polish_CI_AS", "Zażółć")                         -- 1250
            , ("Turkish_CI_AS", "Işık")                          -- 1254
            , ("Hebrew_CI_AS", "שלום")                           -- 1255
            , ("Arabic_CI_AS", "مرحبا")                          -- 1256
            , ("Thai_CI_AS", "ภาษาไทย")                          -- 874
            , ("Vietnamese_CI_AS", "Đông")                       -- 1258
            , ("Latin1_General_100_CI_AS_SC_UTF8", "日本語 café") -- UTF-8
            ]
      mapM_ (\(coll, s) -> do
              r <- quickQuery' c ("SELECT CAST(? COLLATE " ++ coll ++ " AS varchar(100))") [toSql s]
              (coll, r) `shouldBe` (coll, [[SqlString s]])
              ) collations

    it "decodes text and varchar(max) columns" $ withTable settings "a text COLLATE Japanese_CI_AS, b varchar(max) COLLATE Cyrillic_General_CI_AS" $ \c -> do
      _ <- run c "INSERT INTO #t VALUES (?, ?)" [toSql ("テキスト" :: String), toSql (replicate 3000 'Ж')]
      r <- quickQuery' c "SELECT a, b FROM #t" []
      r `shouldBe` [[SqlString "テキスト", SqlString (replicate 3000 'Ж')]]

  describe "statements" $ do
    it "returns the number of rows affected" $ withTable settings "id int, name nvarchar(50)" $ \c -> do
      n1 <- run c "INSERT INTO #t VALUES (?, ?), (?, ?)" [toSql (1 :: Int), toSql ("a" :: String), toSql (2 :: Int), SqlNull]
      n2 <- run c "UPDATE #t SET name = ? WHERE id > ?" [toSql ("b" :: String), toSql (0 :: Int)]
      n3 <- run c "DELETE FROM #t WHERE id = 1" []
      (n1, n2, n3) `shouldBe` (2, 2, 1)

    it "executes many" $ withTable settings "id int, name nvarchar(50)" $ \c -> do
      st <- prepare c "INSERT INTO #t (id, name) VALUES (?, ?)"
      executeMany st [[toSql i, toSql (show i)] | i <- [1 .. 10 :: Int]]
      r <- quickQuery' c "SELECT COUNT(*), SUM(id) FROM #t" []
      r `shouldBe` [[SqlInt32 10, SqlInt32 55]]

    it "inserts NULL into typed columns" $ withTable settings "i int NULL, s nvarchar(10) NULL, d date NULL, b varbinary(10) NULL" $ \c -> do
      _ <- run c "INSERT INTO #t (i, s, d) VALUES (?, ?, ?)" [SqlNull, SqlNull, SqlNull]
      r <- quickQuery' c "SELECT i, s, d, b FROM #t" []
      r `shouldBe` [[SqlNull, SqlNull, SqlNull, SqlNull]]
      map (map fromSql) r `shouldBe` [[Nothing, Nothing, Nothing, Nothing :: Maybe Int32]]

  describe "result sets" $ do
    let numbers n = "SELECT TOP (" ++ show (n :: Int) ++ ") CAST(ROW_NUMBER() OVER (ORDER BY (SELECT NULL)) AS int) AS n FROM sys.all_columns a CROSS JOIN sys.all_columns b"
        int1 r = case r of
          Just [v] -> fromSql v :: Int
          _ -> -1

    it "lets other statements run while a result set is being fetched" $ withConn settings $ \c -> do
      st <- prepare c (numbers 3)
      _ <- execute st []
      r1 <- fetchRow st
      r <- quickQuery' c "SELECT 42" []
      rest' <- fetchAllRows' st
      (int1 r1, r, map (map fromSql) rest') `shouldBe` (1, [[SqlInt32 42]], [[2], [3 :: Int]])

    it "reads the rows of lazy fetchAllRows before the next statement" $ withConn settings $ \c -> do
      st <- prepare c (numbers 1000)
      _ <- execute st []
      rows <- fetchAllRows st
      _ <- quickQuery' c "SELECT 1" []
      length rows `shouldBe` 1000

    it "finishes a large result set and keeps the connection usable" $ withConn settings $ \c -> do
      st <- prepare c (numbers 200000)
      _ <- execute st []
      rs <- mapM (const (fetchRow st)) [1 .. 3 :: Int]
      finish st
      r <- quickQuery' c "SELECT 2" []
      (map int1 rs, r) `shouldBe` ([1, 2, 3], [[SqlInt32 2]])

    it "runs the rest of a batch when a statement is finished" $ withTable settings "id int" $ \c -> do
      st <- prepare c "SELECT 1; INSERT INTO #t VALUES (7)"
      _ <- execute st []
      finish st
      r <- quickQuery' c "SELECT id FROM #t" []
      r `shouldBe` [[SqlInt32 7]]

    it "re-executes a statement whose rows are not all fetched" $ withConn settings $ \c -> do
      st <- prepare c (numbers 1000)
      _ <- execute st []
      _ <- fetchRow st
      _ <- execute st []
      rows <- fetchAllRows' st
      length rows `shouldBe` 1000

    it "throws an error of the request when the rows are fetched" $ withConn settings $ \c -> do
      st <- prepare c "SELECT 10 / (n - 3) FROM (VALUES (1), (2), (3), (4)) v(n)"
      (execute st [] >> fetchAllRows' st) `shouldThrow` (\e -> seNativeError e == 8134)
      r <- quickQuery' c "SELECT 3" []
      r `shouldBe` [[SqlInt32 3]]

    it "disconnects while a result set is being fetched" $ do
      c <- connectMSSQL settings
      st <- prepare c (numbers 200000)
      _ <- execute st []
      r <- fetchRow st
      disconnect c
      int1 r `shouldBe` 1

    it "uses the connection of mssql-simple while a result set is being fetched" $ withConn settings $ \c -> do
      st <- prepare c (numbers 3)
      _ <- execute st []
      _ <- fetchRow st
      [Only n] <- withRawConnection c $ \raw -> Q.query_ raw "SELECT 5" :: IO [Only Int]
      rest' <- fetchAllRows' st
      (n, length rest') `shouldBe` (5, 2)

  describe "transactions" $ do
    it "commits" $ withDboTable settings "hdbc_mssql_tx" "id int" $ \c -> do
      _ <- run c "INSERT INTO dbo.hdbc_mssql_tx VALUES (?)" [toSql (1 :: Int)]
      commit c
      r <- withConn settings $ \c2 -> quickQuery' c2 "SELECT id FROM dbo.hdbc_mssql_tx" []
      r `shouldBe` [[SqlInt32 1]]

    it "rolls back" $ withTable settings "id int" $ \c -> do
      commit c
      _ <- run c "INSERT INTO #t VALUES (1)" []
      rollback c
      r <- quickQuery' c "SELECT COUNT(*) FROM #t" []
      r `shouldBe` [[SqlInt32 0]]

    it "rolls back with withTransaction" $ withTable settings "id int" $ \c -> do
      commit c
      handleSql (\_ -> return ()) $ withTransaction c $ \c' -> do
        _ <- run c' "INSERT INTO #t VALUES (1)" []
        throwSqlError (SqlError "" 0 "abort")
      r <- quickQuery' c "SELECT COUNT(*) FROM #t" []
      r `shouldBe` [[SqlInt32 0]]

    it "does not commit on disconnect" $ withDboTable settings "hdbc_mssql_tx2" "id int" $ \c -> do
      withConn settings $ \c2 -> do
        _ <- run c2 "INSERT INTO dbo.hdbc_mssql_tx2 VALUES (1)" []
        return ()
      r <- quickQuery' c "SELECT COUNT(*) FROM dbo.hdbc_mssql_tx2" []
      r `shouldBe` [[SqlInt32 0]]

  describe "errors" $ do
    it "throws SqlError with the error number" $ withConn settings $ \c -> do
      r <- catchSql (quickQuery' c "SELECT * FROM no_such_table" [] >> return Nothing) (return . Just)
      fmap seNativeError r `shouldBe` Just 208
      fmap (("no_such_table" `isInfixOf`) . seErrorMsg) r `shouldBe` Just True

    it "keeps the connection usable after an error" $ withConn settings $ \c -> do
      catchSql (run c "SELECT 1/0" [] >> return ()) (\_ -> return ())
      r <- quickQuery' c "SELECT ?" [toSql (2 :: Int)]
      r `shouldBe` [[SqlInt64 2]]

  describe "metadata" $ do
    it "lists tables and describes one" $
      withDboTable settings "hdbc_mssql_meta" "id int NOT NULL, name nvarchar(20) NULL, amount decimal(10,2)" $ \c -> do
        ts <- getTables c
        d <- describeTable c "dbo.hdbc_mssql_meta"
        ts `shouldSatisfy` elem "hdbc_mssql_meta"
        map fst d `shouldBe` ["id", "name", "amount"]
        map (colNullable . snd) d `shouldBe` [Just False, Just True, Just True]
        map (colType . snd) d `shouldBe` [SqlIntegerT, SqlWVarCharT, SqlDecimalT]
        d' <- describeTable c "hdbc_mssql_meta"
        map fst d' `shouldBe` ["id", "name", "amount"]

    it "qualifies the tables of other schemas" $ withConn settings $ \c -> do
      runRaw c "IF SCHEMA_ID('hdbc_mssql_s') IS NULL EXEC('CREATE SCHEMA hdbc_mssql_s')"
      runRaw c "IF OBJECT_ID('hdbc_mssql_s.t') IS NOT NULL DROP TABLE hdbc_mssql_s.t; CREATE TABLE hdbc_mssql_s.t (x int)"
      ts <- getTables c
      d <- describeTable c "hdbc_mssql_s.t"
      rollback c
      ts `shouldSatisfy` elem "hdbc_mssql_s.t"
      map fst d `shouldBe` ["x"]

    it "describes a temporary table" $ withTable settings "a int NOT NULL, b varchar(5)" $ \c -> do
      d <- describeTable c "#t"
      map fst d `shouldBe` ["a", "b"]
      map (colType . snd) d `shouldBe` [SqlIntegerT, SqlVarCharT]

    it "fails for a table that does not exist" $ withConn settings $ \c -> do
      describeTable c "no_such_table" `shouldThrow` (\e -> seNativeError e == -1)
      describeTable c "sys.objects; DROP TABLE x --" `shouldThrow` (\e -> seNativeError e == -1)
