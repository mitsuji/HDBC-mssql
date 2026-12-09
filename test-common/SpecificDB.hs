-- | The SQL Server specific part of the tests ported from HDBC-postgresql
-- (see README.md in this directory).
module SpecificDB where
import Data.Maybe (fromMaybe, isNothing)
import Database.HDBC
import Database.HDBC.MSSQL
import System.Environment (lookupEnv)

-- | MSSQL_HOST, MSSQL_PORT, MSSQL_USER, MSSQL_PASSWORD, MSSQL_DATABASE,
-- MSSQL_CA_FILE as in the integration tests; in autocommit mode
-- ('optAutoCommit') when MSSQL_AUTOCOMMIT is set (runtests runs the tests
-- in both modes).
connectDB :: IO Connection
connectDB = handleSqlError $ do
  host <- fromMaybe "localhost" <$> lookupEnv "MSSQL_HOST"
  port <- maybe 1433 read <$> lookupEnv "MSSQL_PORT"
  user <- fromMaybe "sa" <$> lookupEnv "MSSQL_USER"
  pass <- fromMaybe "" <$> lookupEnv "MSSQL_PASSWORD"
  db   <- fromMaybe "master" <$> lookupEnv "MSSQL_DATABASE"
  caFile <- lookupEnv "MSSQL_CA_FILE"
  auto <- maybe False (not . null) <$> lookupEnv "MSSQL_AUTOCOMMIT"
  connectMSSQLWith defaultOptions { optAutoCommit = auto } defaultConnectSettings
    { csHost = host
    , csPort = port
    , csDatabase = db
    , csAuthentication = SqlPassword user pass
    , csCAFile = caFile
    , csTrustServerCertificate = isNothing caFile
    }

-- | The column type for a value of TestTime. SQL Server has no time with a
-- time zone and no interval: datetimeoffset and numbers.
dateTimeTypeOfSqlValue :: SqlValue -> String
dateTimeTypeOfSqlValue (SqlLocalDate _) = "date"
dateTimeTypeOfSqlValue (SqlLocalTimeOfDay _) = "time"
dateTimeTypeOfSqlValue (SqlZonedLocalTimeOfDay _ _) = "datetimeoffset"
dateTimeTypeOfSqlValue (SqlLocalTime _) = "datetime2"
dateTimeTypeOfSqlValue (SqlZonedTime _) = "datetimeoffset"
dateTimeTypeOfSqlValue (SqlUTCTime _) = "datetimeoffset"
dateTimeTypeOfSqlValue (SqlDiffTime _) = "decimal(38,12)"
dateTimeTypeOfSqlValue (SqlPOSIXTime _) = "decimal(38,12)"
dateTimeTypeOfSqlValue (SqlEpochTime _) = "bigint"
dateTimeTypeOfSqlValue (SqlTimeDiff _) = "bigint"
dateTimeTypeOfSqlValue _ = "nvarchar(max)"

supportsFracTime :: Bool
supportsFracTime = True
