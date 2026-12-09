{-# LANGUAGE OverloadedStrings #-}

-- | Tests against a real SQL Server. Settings from the environment:
-- MSSQL_HOST (skipped when unset), MSSQL_PORT, MSSQL_USER, MSSQL_PASSWORD,
-- MSSQL_DATABASE, MSSQL_CA_FILE (validate the server certificate with this CA;
-- otherwise the certificate is trusted).
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Exception (SomeException, bracket, evaluate, try)
import Control.Monad (forM, forM_)
import qualified Data.ByteString as B
import Data.Int (Int32, Int64)
import Data.Ratio ((%))
import Data.Word (Word64)
import Data.List (intercalate, isInfixOf, sort)
import Data.Maybe (fromMaybe, isNothing)
import qualified Data.Text as T
import Data.Time
import System.Timeout (timeout)
import System.Environment (lookupEnv)
import System.Exit (exitSuccess)
import Test.Hspec hiding (shouldBe)
import qualified Test.Hspec as H

import Database.HDBC
import Database.HDBC.MSSQL
import Database.MSSQLServer.Query (Only (..))
import qualified Database.MSSQLServer.Query as Q
import Database.Tds.Message (MetaColumnData (..), TypeInfo (..))
import Database.HDBC.MSSQL.Internal.CodePage (collationCodePage)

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

zoned :: SqlValue -> Maybe ZonedTime
zoned (SqlZonedTime z) = Just z
zoned _ = Nothing

codePage :: TypeInfo -> Maybe Int
codePage (TIBigVarChar _ co) = Just (fromIntegral (collationCodePage co))
codePage _ = Nothing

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
              -- the collations of the server (no _UTF8 before SQL Server 2019)
              known <- quickQuery' c "SELECT COUNT(*) FROM fn_helpcollations() WHERE name = ?" [toSql coll]
              if known /= [[SqlInt32 1]] then return () else do
                r <- quickQuery' c ("SELECT CAST(? COLLATE " ++ coll ++ " AS varchar(100))") [toSql s]
                (coll, r) `shouldBe` (coll, [[SqlString s]])
              ) collations

    it "decodes text and varchar(max) columns" $ withTable settings "a text COLLATE Japanese_CI_AS, b varchar(max) COLLATE Cyrillic_General_CI_AS" $ \c -> do
      _ <- run c "INSERT INTO #t VALUES (?, ?)" [toSql ("テキスト" :: String), toSql (replicate 3000 'Ж')]
      r <- quickQuery' c "SELECT a, b FROM #t" []
      r `shouldBe` [[SqlString "テキスト", SqlString (replicate 3000 'Ж')]]

  describe "value boundaries" $ do
    let roundTrip c v = do
          r <- quickQuery' c "SELECT ?" [v]
          case r of
            [[x]] -> return x
            _ -> fail ("unexpected result: " ++ show r)
        select c e = do
          r <- quickQuery' c ("SELECT " ++ e) []
          case r of
            [[x]] -> return x
            _ -> fail ("unexpected result: " ++ show r)
        n38 = 10 ^ (38 :: Int) - 1 :: Integer

    it "round-trips the limits of the integer types" $ withConn settings $ \c -> do
      mapM_ (\v -> roundTrip c v >>= (`shouldBe` v))
        [ SqlInt32 minBound, SqlInt32 maxBound, SqlInt64 minBound, SqlInt64 maxBound ]
      roundTrip c (SqlWord64 maxBound) >>= (`shouldBe` SqlRational (toRational (maxBound :: Word64)))
      roundTrip c (SqlInteger (negate n38)) >>= (`shouldBe` SqlRational (fromInteger (negate n38)))
      mapM_ (\(e, v) -> select c e >>= (`shouldBe` v))
        [ ("CAST(0 AS tinyint)", SqlInt32 0), ("CAST(255 AS tinyint)", SqlInt32 255)
        , ("CAST(-32768 AS smallint)", SqlInt32 (-32768)), ("CAST(32767 AS smallint)", SqlInt32 32767)
        , ("CAST(-2147483648 AS int)", SqlInt32 minBound)
        , ("CAST(-9223372036854775808 AS bigint)", SqlInt64 (minBound :: Int64))
        , ("CAST(9223372036854775807 AS bigint)", SqlInt64 (maxBound :: Int64))
        ]

    it "round-trips the limits of decimal" $ withConn settings $ \c -> do
      let small = negate n38 % 10 ^ (38 :: Int)
      mapM_ (\v -> roundTrip c v >>= (`shouldBe` v))
        [ SqlRational (fromInteger n38), SqlRational (fromInteger (negate n38)), SqlRational small
        , SqlRational 0, SqlRational (-0.5), SqlRational (1 % 10 ^ (38 :: Int)) ]
      mapM_ (\(e, v) -> select c e >>= (`shouldBe` v))
        [ ("CAST('99999999999999999999999999999999999999' AS decimal(38, 0))", SqlRational (fromInteger n38))
        , ("CAST('-9999999999999999999.9999999999999999999' AS decimal(38, 19))", SqlRational (negate n38 % 10 ^ (19 :: Int)))
        , ("CAST(-1.5 AS numeric(2, 1))", SqlRational (-1.5))
        , ("CAST(0 AS decimal(1, 0))", SqlRational 0)
        ]

    it "reads the limits of money and smallmoney" $ withConn settings $ \c ->
      mapM_ (\(e, v) -> select c e >>= (`shouldBe` v))
        [ ("CAST('922337203685477.5807' AS money)", SqlRational 922337203685477.5807)
        , ("CAST('-922337203685477.5808' AS money)", SqlRational (-922337203685477.5808))
        , ("CAST('214748.3647' AS smallmoney)", SqlRational 214748.3647)
        , ("CAST('-214748.3648' AS smallmoney)", SqlRational (-214748.3648))
        , ("CAST('0.0001' AS money)", SqlRational 0.0001)
        ]

    it "round-trips the limits of float, empty strings and empty bytes" $ withConn settings $ \c -> do
      mapM_ (\v -> roundTrip c v >>= (`shouldBe` v))
        [ SqlDouble 1.7976931348623157e308, SqlDouble (-1.7976931348623157e308)
        , SqlDouble 2.2250738585072014e-308, SqlDouble 0
        , SqlString "", SqlByteString B.empty, SqlBool False ]
      select c "CAST(3.4028235e38 AS real)" >>= (`shouldBe` SqlDouble 3.4028234663852886e38)
      select c "CAST('' AS varchar(10))" >>= (`shouldBe` SqlString "")

    it "rounds the fractions of datetime2 and time to their precision" $ withConn settings $ \c -> do
      let day = fromGregorian 2024 1 2
          fractions = [56, 56.1, 56.12, 56.123, 56.1235, 56.12346, 56.123457, 56.1234567]
      forM_ (zip [0 :: Int ..] fractions) $ \(p, sec) -> do
        dt <- select c ("CAST('2024-01-02 12:34:56.1234567' AS datetime2(" ++ show p ++ "))")
        t <- select c ("CAST('12:34:56.1234567' AS time(" ++ show p ++ "))")
        dto <- select c ("CAST('2024-01-02 12:34:56.1234567 +09:00' AS datetimeoffset(" ++ show p ++ "))")
        (p, dt) `shouldBe` (p, SqlLocalTime (LocalTime day (TimeOfDay 12 34 sec)))
        (p, t) `shouldBe` (p, SqlLocalTimeOfDay (TimeOfDay 12 34 sec))
        (p, fmap zonedTimeToLocalTime (zoned dto)) `shouldBe` (p, Just (LocalTime day (TimeOfDay 12 34 sec)))
      -- datetime: in 1/300 s (.997 is 299/300), truncated to picoseconds
      select c "CAST('2024-01-02 12:34:56.997' AS datetime)" >>= (`shouldBe` SqlLocalTime (LocalTime day (TimeOfDay 12 34 (fromRational (56 + 299 % 300)))))
      select c "CAST('2024-01-02 12:34:56.999' AS datetime)" >>= (`shouldBe` SqlLocalTime (LocalTime day (TimeOfDay 12 34 57)))
      select c "CAST('2024-01-02 12:34:29.998' AS smalldatetime)" >>= (`shouldBe` SqlLocalTime (LocalTime day (TimeOfDay 12 34 0)))

    it "round-trips the first and the last day" $ withConn settings $ \c -> do
      let first = fromGregorian 1 1 1
          lastDay = fromGregorian 9999 12 31
          endOfDay = TimeOfDay 23 59 59.9999999
      mapM_ (\v -> roundTrip c v >>= (`shouldBe` v))
        [ SqlLocalDate first, SqlLocalDate lastDay
        , SqlLocalTime (LocalTime first midnight), SqlLocalTime (LocalTime lastDay endOfDay)
        , SqlLocalTimeOfDay midnight, SqlLocalTimeOfDay endOfDay ]
      select c "CAST('0001-01-01' AS date)" >>= (`shouldBe` SqlLocalDate first)
      select c "CAST('9999-12-31 23:59:59.9999999' AS datetime2)" >>= (`shouldBe` SqlLocalTime (LocalTime lastDay endOfDay))
      select c "CAST('1753-01-01' AS datetime)" >>= (`shouldBe` SqlLocalTime (LocalTime (fromGregorian 1753 1 1) midnight))
      select c "CAST('9999-12-31 23:59:59.997' AS datetime)" >>= (`shouldBe` SqlLocalTime (LocalTime lastDay (TimeOfDay 23 59 (fromRational (59 + 299 % 300)))))
      select c "CAST('1900-01-01' AS smalldatetime)" >>= (`shouldBe` SqlLocalTime (LocalTime (fromGregorian 1900 1 1) midnight))
      select c "CAST('2079-06-06 23:59' AS smalldatetime)" >>= (`shouldBe` SqlLocalTime (LocalTime (fromGregorian 2079 6 6) (TimeOfDay 23 59 0)))

    it "keeps the offset of datetimeoffset" $ withConn settings $ \c -> do
      forM_ [("+05:45", 345), ("-12:00", -720), ("+14:00", 840), ("+00:00", 0)] $ \(o, mins) -> do
        v <- select c ("CAST('2024-01-02 03:04:05.1234567 " ++ o ++ "' AS datetimeoffset)")
        (o, fmap (\z -> (zonedTimeToLocalTime z, timeZoneMinutes (zonedTimeZone z))) (zoned v))
          `shouldBe` (o, Just (LocalTime (fromGregorian 2024 1 2) (TimeOfDay 3 4 5.1234567), mins))
        let zt = ZonedTime (LocalTime (fromGregorian 2024 1 2) (TimeOfDay 3 4 5.5)) (minutesToTimeZone mins)
        r <- roundTrip c (SqlZonedTime zt)
        (o, fmap (\z -> (zonedTimeToLocalTime z, timeZoneMinutes (zonedTimeZone z))) (zoned r))
          `shouldBe` (o, Just (zonedTimeToLocalTime zt, mins))
      v <- select c "CAST('0001-01-01 00:00:00 -14:00' AS datetimeoffset)"
      fmap zonedTimeToUTC (zoned v) `shouldBe` Just (UTCTime (fromGregorian 1 1 1) 50400)

    it "sends the other time values as numbers and datetimeoffset" $ withConn settings $ \c -> do
      roundTrip c (SqlPOSIXTime 1700000000.5) >>= (`shouldBe` SqlRational 1700000000.5)
      roundTrip c (SqlDiffTime 1.25) >>= (`shouldBe` SqlRational 1.25)
      roundTrip c (SqlEpochTime 1700000000) >>= (`shouldBe` SqlInt64 1700000000)
      roundTrip c (SqlTimeDiff (-42)) >>= (`shouldBe` SqlInt64 (-42))
      r <- roundTrip c (SqlZonedLocalTimeOfDay (TimeOfDay 1 2 3) (minutesToTimeZone 330))
      fmap (\z -> (zonedTimeToLocalTime z, timeZoneMinutes (zonedTimeZone z))) (zoned r)
        `shouldBe` Just (LocalTime (fromGregorian 1900 1 1) (TimeOfDay 1 2 3), 330)
      -- the server stores what it is sent
      r' <- quickQuery' c "SELECT DATEDIFF_BIG(second, '1970-01-01', DATEADD(second, CAST(? AS int), '1970-01-01'))" [SqlEpochTime 86400]
      r' `shouldBe` [[SqlInt64 86400]]

  describe "collations" $ do
    let chunksOf n xs = if null xs then [] else take n xs : chunksOf n (drop n xs)
        -- characters of many scripts: those not in the code page of a
        -- collation are converted by the server (to '?' or a similar one)
        sample = "aZ09 éèüßñçåøæœŠšŽžŸ€‚„…†‡‰‹›“”•–—™ ĄąĆćĘęŁłŃńŚśŹźŻż ŐőŰű ĞğİıŞş ЖжЩщЁёЇїЎў ΑαΩωΆά שלוםאת عربيةپچ ไทยกข đĐơƯ ĀāĒēĪī ÅåÄäÖö ¡¿°±²³µ¶·¹º»¼½¾ 日本語カタカナひらがな 中文简体繁體 한국어 ｱｲｳ ①②"
        lit = "N'" ++ sample ++ "'"

    it "knows the code page of every collation" $ withConn settings $ \c -> do
      -- the _UTF8 collations are sent as nvarchar (the client does not
      -- announce UTF-8 support): checked by the next test
      rows <- quickQuery' c (unwords
                [ "SELECT name, CAST(COLLATIONPROPERTY(name, 'CodePage') AS int) FROM fn_helpcollations()"
                , "WHERE COLLATIONPROPERTY(name, 'CodePage') <> 0 AND name NOT LIKE '%[_]UTF8' ORDER BY name" ]) []
      let colls = [ (fromSql n, fromSql cp) | [n, cp] <- rows ] :: [(String, Int)]
      wrong <- fmap concat $ forM (chunksOf 500 colls) $ \ch -> do
        let sel = "SELECT " ++ intercalate ", " [ "CAST('a' COLLATE " ++ n ++ " AS varchar(1))" | (n, _) <- ch ]
        cols <- withRawConnection c $ \raw ->
          Q.queryMultiple raw (T.pack sel) [] $ \rs -> fromMaybe [] <$> Q.nextResultSet rs
        return [ (n, cp, show ti) | ((n, cp), MetaColumnData _ _ ti _ _) <- zip ch cols, codePage ti /= Just cp ]
      length colls `shouldSatisfy` (> 0)
      wrong `shouldBe` []

    it "decodes varchar as the server converts it to nvarchar, in every collation" $ withConn settings $ \c -> do
      rows <- quickQuery' c "SELECT name FROM fn_helpcollations() WHERE COLLATIONPROPERTY(name, 'CodePage') <> 0 ORDER BY name" []
      let colls = [ fromSql n | [n] <- rows ] :: [String]
      wrong <- fmap concat $ forM (chunksOf 400 colls) $ \ch -> do
        let sel = "SELECT " ++ intercalate ", " (concat
                    [ [ "CAST(" ++ lit ++ " COLLATE " ++ n ++ " AS varchar(400))"
                      , "CAST(CAST(" ++ lit ++ " COLLATE " ++ n ++ " AS varchar(400)) AS nvarchar(400))" ]
                    | n <- ch ])
        r <- quickQuery' c sel []
        let pairs (a : b : xs) = (a, b) : pairs xs
            pairs _ = []
        return [ (n, ours, server) | [row] <- [r], (n, (ours, server)) <- zip ch (pairs row), ours /= server ]
      length colls `shouldSatisfy` (> 0)
      wrong `shouldBe` []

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

    it "fetches two statements alternately" $ withConn settings $ \c -> do
      st1 <- prepare c (numbers 5)
      st2 <- prepare c (numbers 5)
      _ <- execute st1 []
      a1 <- fetchRow st1
      _ <- execute st2 []
      rs <- forM [1 .. 4 :: Int] $ \_ -> do
        x <- fetchRow st2
        y <- fetchRow st1
        return (int1 x, int1 y)
      e1 <- fetchRow st1
      e2 <- fetchRow st2
      (int1 a1, rs, e1, e2) `shouldBe` (1, [(1, 2), (2, 3), (3, 4), (4, 5)], Nothing, Just [SqlInt32 5])

    it "keeps the rows of a statement when another fails" $ withConn settings $ \c -> do
      st <- prepare c (numbers 1000)
      _ <- execute st []
      _ <- fetchRow st
      r <- try (quickQuery' c "SELECT * FROM no_such_table" [])
      either (\e -> seNativeError e) (const 0) r `shouldBe` 208
      rows <- fetchAllRows' st
      length rows `shouldBe` 999

    it "serializes the statements of threads on one connection" $ withConn settings $ \c -> do
      results <- forM [1 .. 8 :: Int] $ \t -> do
        v <- newEmptyMVar
        _ <- forkIO $ do
          r <- try $ forM [1 .. 20 :: Int] $ \i -> do
            rows <- quickQuery' c (numbers 50) []
            r' <- quickQuery' c "SELECT ?, ?" [toSql t, toSql i]
            return (sort (map (map fromSql) rows) == [[n] | n <- [1 .. 50 :: Int]]
                    && r' == [[SqlInt64 (fromIntegral t), SqlInt64 (fromIntegral i)]])
          putMVar v (r :: Either SomeException [Bool])
        return v
      rs <- timeout 120000000 (mapM takeMVar results)
      fmap (map (either (Left . show) (Right . and))) rs `shouldBe` Just (replicate 8 (Right True))

    it "reads rows larger than the read-ahead" $ withConn settings $ \c -> do
      let big = "SELECT n, REPLICATE(CAST(CHAR(64 + n) AS varchar(max)), 2000000) FROM (" ++ numbers 20 ++ ") t ORDER BY n"
          check rows = [ (fromSql n :: Int, length s', all (== toEnum (64 + fromSql n)) s') | [n, SqlString s'] <- rows ]
          expected = [ (n, 2000000, True) | n <- [1 .. 20 :: Int] ]
      st <- prepare c big
      _ <- execute st []
      rows <- fetchAllRows' st
      check rows `shouldBe` expected
      -- read into memory by another statement
      _ <- execute st []
      Just r1 <- fetchRow st
      _ <- quickQuery' c "SELECT 1" []
      rows' <- fetchAllRows' st
      check (r1 : rows') `shouldBe` expected

    it "fetches nothing after finish and finishes twice" $ withConn settings $ \c -> do
      st <- prepare c (numbers 100)
      r0 <- fetchRow st
      finish st
      _ <- execute st []
      _ <- fetchRow st
      finish st
      finish st
      r <- fetchRow st
      names <- getColumnNames st
      (r0, r, names) `shouldBe` (Nothing, Nothing, ["n"])

    it "fetches after an error of the statement" $ withConn settings $ \c -> do
      st <- prepare c "SELECT 1 / 0"
      (execute st [] >> fetchAllRows' st) `shouldThrow` (\e -> seNativeError e == 8134)
      r <- fetchRow st
      finish st
      r `shouldBe` Nothing

    it "is interrupted while fetching and keeps the connection usable" $ withConn settings $ \c -> do
      -- NOWAIT: the server sends the rows before the delay
      st <- prepare c "SELECT 1; RAISERROR('', 0, 1) WITH NOWAIT; WAITFOR DELAY '00:00:02'; SELECT 2"
      _ <- execute st []
      a <- fetchRow st
      r <- timeout 300000 (fetchRow st)
      r' <- quickQuery' c "SELECT 3" []
      b <- fetchRow st
      (int1 a, r, r', b) `shouldBe` (1, Nothing, [[SqlInt32 3]], Nothing)

    it "is interrupted while executing and cancels the request" $ withConn settings $ \c -> do
      forM_ [[], [toSql (1 :: Int)]] $ \ps -> do
        st <- prepare c (if null ps then "WAITFOR DELAY '00:00:05'; SELECT 1" else "WAITFOR DELAY '00:00:05'; SELECT ?")
        t0 <- getCurrentTime
        r <- timeout 300000 (execute st ps)
        r' <- quickQuery' c "SELECT 4" []
        t1 <- getCurrentTime
        (r, r') `shouldBe` (Nothing, [[SqlInt32 4]])
        diffUTCTime t1 t0 `shouldSatisfy` (< 4)

    it "cancels a request after the command timeout" $ withConn settings { csCommandTimeout = Just 1 } $ \c -> do
      let isTimeout e = (seState e, seNativeError e) == ("HYT00", -2)
      t0 <- getCurrentTime
      run c "WAITFOR DELAY '00:00:05'" [] `shouldThrow` isTimeout
      runRaw c "WAITFOR DELAY '00:00:05'" `shouldThrow` isTimeout
      t1 <- getCurrentTime
      diffUTCTime t1 t0 `shouldSatisfy` (< 8)
      r1 <- quickQuery' c "SELECT 5" []
      -- while streaming
      st <- prepare c "SELECT 1; RAISERROR('', 0, 1) WITH NOWAIT; WAITFOR DELAY '00:00:05'; SELECT 2"
      _ <- execute st []
      fetchAllRows' st `shouldThrow` isTimeout
      r3 <- quickQuery' c "SELECT 6" []
      (r1, r3) `shouldBe` ([[SqlInt32 5]], [[SqlInt32 6]])

    it "throws when the session is killed while streaming" $ withConn settings $ \c2 -> do
      c <- connectMSSQL settings
      [[spid]] <- quickQuery' c "SELECT @@SPID" []
      st <- prepare c (numbers 200000)
      _ <- execute st []
      _ <- fetchRow st
      k <- try (runRaw c2 ("KILL " ++ show (fromSql spid :: Int)))
      case k of
        Left e -> do
          _ <- try (disconnect c) :: IO (Either SomeException ())
          pendingWith ("KILL failed: " ++ seErrorMsg e)
        Right () -> do
          r <- timeout 30000000 (try (fetchAllRows' st >>= evaluate . length))
          r' <- timeout 30000000 (try (quickQuery' c "SELECT 1" []))
          _ <- timeout 30000000 (try (disconnect c) :: IO (Either SomeException ()))
          fmap (either (const "error" :: SomeException -> String) show) r `shouldBe` Just "error"
          fmap (either (const "error" :: SomeException -> String) show) r' `shouldBe` Just "error"

  describe "lastInsertId" $ do
    let withIdTable cols act = bracket (connectMSSQLWith defaultOptions { optLastInsertId = True } settings) disconnect $ \c -> do
          runRaw c ("CREATE TABLE #t (" ++ cols ++ ")")
          act c
        idCols = "id int IDENTITY(1,1) PRIMARY KEY, name nvarchar(20)"
    it "is the identity value of the last INSERT" $ withIdTable idCols $ \c -> do
      lastInsertId c `shouldReturn` Nothing
      n <- run c "INSERT INTO #t (name) VALUES (?)" [toSql ("a" :: String)]
      n `shouldBe` 1
      lastInsertId c `shouldReturn` Just 1
      _ <- run c "INSERT INTO #t (name) VALUES (?)" [toSql ("b" :: String)]
      lastInsertId c `shouldReturn` Just 2
      quickQuery' c "SELECT id, name FROM #t ORDER BY id" [] `shouldReturn`
        [[SqlInt32 1, SqlString "a"], [SqlInt32 2, SqlString "b"]]
    it "is kept by the statements that are not INSERTs" $ withIdTable idCols $ \c -> do
      _ <- run c "INSERT INTO #t (name) VALUES (?)" [toSql ("a" :: String)]
      _ <- run c "UPDATE #t SET name = ? WHERE id = 1" [toSql ("b" :: String)]
      _ <- quickQuery' c "SELECT * FROM #t" []
      lastInsertId c `shouldReturn` Just 1
    it "works without parameters, after comments, with a line comment at the end" $ withIdTable idCols $ \c -> do
      n <- run c "/* add */ -- a row\n insert #t (name) VALUES (N'a') -- the end" []
      n `shouldBe` 1
      lastInsertId c `shouldReturn` Just 1
      st <- prepare c "INSERT INTO #t (name) VALUES (N'b')"
      executeRaw st
      lastInsertId c `shouldReturn` Just 2
    it "is the last value of an INSERT of several rows, and of executeMany" $ withIdTable idCols $ \c -> do
      n <- run c "INSERT INTO #t (name) VALUES (?), (?), (?)" (map toSql ["a", "b", "c" :: String])
      n `shouldBe` 3
      lastInsertId c `shouldReturn` Just 3
      st <- prepare c "INSERT INTO #t (name) VALUES (?)"
      executeMany st [[toSql ("d" :: String)], [toSql ("e" :: String)]]
      lastInsertId c `shouldReturn` Just 5
    it "keeps the rows of INSERT ... OUTPUT" $ withIdTable idCols $ \c -> do
      st <- prepare c "INSERT INTO #t (name) OUTPUT INSERTED.id, INSERTED.name VALUES (?), (?)"
      _ <- execute st (map toSql ["a", "b" :: String])
      r1 <- fetchRow st
      lastInsertId c `shouldReturn` Just 2  -- the rest of the rows is read first
      r2 <- fetchRow st
      r3 <- fetchRow st
      (r1, r2, r3) `shouldBe` (Just [SqlInt32 1, SqlString "a"], Just [SqlInt32 2, SqlString "b"], Nothing)
    it "reads a numeric(38, 0) identity" $ withIdTable "id numeric(38, 0) IDENTITY(100000000000000000000000000000000000, 1), a int" $ \c -> do
      _ <- run c "INSERT INTO #t (a) VALUES (?)" [toSql (1 :: Int)]
      lastInsertId c `shouldReturn` Just 100000000000000000000000000000000000
    it "is Nothing for a table without IDENTITY, and after a failed INSERT" $ withIdTable "id int PRIMARY KEY" $ \c -> do
      _ <- run c "INSERT INTO #t (id) VALUES (?)" [toSql (1 :: Int)]
      lastInsertId c `shouldReturn` Nothing
      runRaw c "CREATE TABLE #u (id int IDENTITY(1,1) PRIMARY KEY, a int UNIQUE)"
      _ <- run c "INSERT INTO #u (a) VALUES (?)" [toSql (1 :: Int)]
      lastInsertId c `shouldReturn` Just 1
      r <- try (run c "INSERT INTO #u (a) VALUES (?)" [toSql (1 :: Int)])
      either (\e -> seNativeError e) (const 0) r `shouldBe` 2627
      lastInsertId c `shouldReturn` Nothing
    it "is kept by a clone" $ withIdTable idCols $ \c -> do
      c2 <- clone c
      runRaw c2 "CREATE TABLE #t (id int IDENTITY(7,1), a int)"
      _ <- run c2 "INSERT INTO #t (a) VALUES (?)" [toSql (1 :: Int)]
      lastInsertId c2 `shouldReturn` Just 7
      disconnect c2
    it "is Nothing when the option is off" $ withTable settings idCols $ \c -> do
      n <- run c "INSERT INTO #t (name) VALUES (?)" [toSql ("a" :: String)]
      n `shouldBe` 1
      lastInsertId c `shouldReturn` Nothing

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

  describe "optAutoCommit" $ do
    let auto = connectMSSQLWith defaultOptions { optAutoCommit = True } settings
        withAuto = bracket auto disconnect
        tranCount c = quickQuery' c "SELECT @@TRANCOUNT" []
    it "is off by default: a SELECT of a table starts a transaction" $ withConn settings $ \c -> do
      _ <- quickQuery' c "SELECT COUNT(*) FROM sys.objects" []
      tranCount c `shouldReturn` [[SqlInt32 1]]
    it "leaves no transaction open after a statement" $ withAuto $ \c -> do
      _ <- quickQuery' c "SELECT COUNT(*) FROM sys.objects" []
      tranCount c `shouldReturn` [[SqlInt32 0]]
    it "commits each statement" $ withDboTable settings "hdbc_mssql_auto" "id int" $ \c0 -> do
      commit c0
      withAuto $ \c -> do
        _ <- run c "INSERT INTO dbo.hdbc_mssql_auto VALUES (?)" [toSql (1 :: Int)]
        return ()
      r <- quickQuery' c0 "SELECT id FROM dbo.hdbc_mssql_auto" []
      r `shouldBe` [[SqlInt32 1]]
    it "runs statements in a transaction with beginTransaction, commit and rollback" $ withAuto $ \c -> do
      runRaw c "CREATE TABLE #t (id int)"
      beginTransaction c
      _ <- run c "INSERT INTO #t VALUES (?)" [toSql (1 :: Int)]
      tranCount c `shouldReturn` [[SqlInt32 1]]
      rollback c
      tranCount c `shouldReturn` [[SqlInt32 0]]
      beginTransaction c
      _ <- run c "INSERT INTO #t VALUES (?)" [toSql (2 :: Int)]
      commit c
      quickQuery' c "SELECT id FROM #t" [] `shouldReturn` [[SqlInt32 2]]
    it "commits with inTransaction, and rolls back when it throws" $ withAuto $ \c -> do
      runRaw c "CREATE TABLE #t (id int)"
      r <- inTransaction c $ \c' -> run c' "INSERT INTO #t VALUES (?), (?)" [toSql (1 :: Int), toSql (2 :: Int)]
      r `shouldBe` 2
      handleSql (\_ -> return ()) $ inTransaction c $ \c' -> do
        _ <- run c' "INSERT INTO #t VALUES (3)" []
        throwSqlError (SqlError "" 0 "abort")
      quickQuery' c "SELECT id FROM #t ORDER BY id" [] `shouldReturn` [[SqlInt32 1], [SqlInt32 2]]
      tranCount c `shouldReturn` [[SqlInt32 0]]
    it "does not nest beginTransaction" $ withAuto $ \c -> do
      beginTransaction c
      beginTransaction c
      tranCount c `shouldReturn` [[SqlInt32 1]]
      rollback c
      tranCount c `shouldReturn` [[SqlInt32 0]]
    it "beginTransaction does nothing without optAutoCommit" $ withConn settings $ \c -> do
      beginTransaction c
      tranCount c `shouldReturn` [[SqlInt32 0]]
      _ <- quickQuery' c "SELECT COUNT(*) FROM sys.objects" []
      beginTransaction c
      tranCount c `shouldReturn` [[SqlInt32 1]]
      rollback c
      tranCount c `shouldReturn` [[SqlInt32 0]]
    it "is kept by a clone, and works with optLastInsertId" $
      bracket (connectMSSQLWith defaultOptions { optAutoCommit = True, optLastInsertId = True } settings) disconnect $ \c0 -> do
        c <- clone c0
        runRaw c "CREATE TABLE #t (id int IDENTITY(1,1), a int)"
        _ <- run c "INSERT INTO #t (a) VALUES (?)" [toSql (1 :: Int)]
        lastInsertId c `shouldReturn` Just 1
        tranCount c `shouldReturn` [[SqlInt32 0]]
        disconnect c
    it "reads a streaming result across beginTransaction and inTransaction" $ withAuto $ \c -> do
      let numbers n = "SELECT TOP (" ++ show (n :: Int) ++ ") CAST(ROW_NUMBER() OVER (ORDER BY (SELECT NULL)) AS int) AS n FROM sys.all_columns a CROSS JOIN sys.all_columns b"
      runRaw c "CREATE TABLE #t (id int)"
      st <- prepare c (numbers 5000)
      _ <- execute st []
      Just r1 <- fetchRow st
      beginTransaction c
      _ <- run c "INSERT INTO #t VALUES (1)" []
      rollback c
      st' <- prepare c (numbers 5000)
      _ <- execute st' []
      Just r1' <- fetchRow st'
      _ <- inTransaction c $ \c' -> run c' "INSERT INTO #t VALUES (2)" []
      rows <- fetchAllRows' st
      rows' <- fetchAllRows' st'
      map (map (map (fromSql :: SqlValue -> Int))) [r1 : rows, r1' : rows'] `shouldBe` replicate 2 (map pure [1 .. 5000 :: Int])
      quickQuery' c "SELECT id FROM #t" [] `shouldReturn` [[SqlInt32 2]]
      tranCount c `shouldReturn` [[SqlInt32 0]]
    it "keeps a transaction open after a statement fails in it" $ withAuto $ \c -> do
      runRaw c "CREATE TABLE #t (id int PRIMARY KEY)"
      beginTransaction c
      _ <- run c "INSERT INTO #t VALUES (1)" []
      run c "INSERT INTO #t VALUES (1)" [] `shouldThrow` (\e -> seNativeError e == 2627)
      tranCount c `shouldReturn` [[SqlInt32 1]]
      rollback c
      quickQuery' c "SELECT COUNT(*) FROM #t" [] `shouldReturn` [[SqlInt32 0]]
      -- inTransaction rolls it back
      r <- try $ inTransaction c $ \c' -> run c' "INSERT INTO #t VALUES (2), (2)" []
      either seNativeError (const 0) r `shouldBe` 2627
      tranCount c `shouldReturn` [[SqlInt32 0]]
      -- without a transaction, a failed statement leaves none
      run c "INSERT INTO #t VALUES (3), (3)" [] `shouldThrow` (\e -> seNativeError e == 2627)
      tranCount c `shouldReturn` [[SqlInt32 0]]
      quickQuery' c "SELECT COUNT(*) FROM #t" [] `shouldReturn` [[SqlInt32 0]]
    it "rolls back a transaction left open by disconnect" $ withDboTable settings "hdbc_mssql_auto" "id int" $ \c0 -> do
      c <- auto
      beginTransaction c
      _ <- run c "INSERT INTO dbo.hdbc_mssql_auto VALUES (1)" []
      disconnect c
      c' <- connectMSSQL settings
      _ <- run c' "INSERT INTO dbo.hdbc_mssql_auto VALUES (2)" []
      disconnect c'
      quickQuery' c0 "SELECT COUNT(*) FROM dbo.hdbc_mssql_auto" [] `shouldReturn` [[SqlInt32 0]]
    it "commits and rolls back without a transaction" $ withAuto $ \c -> do
      commit c
      rollback c
      runRaw c "CREATE TABLE #t (id int)"
      commit c
      rollback c
      quickQuery' c "SELECT COUNT(*) FROM #t" [] `shouldReturn` [[SqlInt32 0]]
      tranCount c `shouldReturn` [[SqlInt32 0]]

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


-- | Equal as shown: the Eq of SqlValue converts values of different
-- constructors (SqlString "1" == SqlInt32 1), which would hide a value read
-- as the wrong type.
shouldBe :: (HasCallStack, Show a) => a -> a -> Expectation
shouldBe a b = show a `H.shouldBe` show b
infix 1 `shouldBe`
