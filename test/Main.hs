{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import Test.Hspec hiding (shouldBe)
import qualified Test.Hspec as H

import Data.Time
import Database.HDBC (SqlValue (..))
import Database.HDBC.ColTypes (SqlColDesc (..), SqlTypeId (..))
import Database.HDBC.MSSQL
import Data.Word (byteSwap32)
import Database.HDBC.MSSQL.Internal.CodePage
import Database.HDBC.MSSQL.Internal.Placeholder
import Database.HDBC.MSSQL.Internal.Value
import Database.MSSQLServer.Query.Param (ParamValue (..))
import Database.Tds.Message (TypeInfo (..), Collation (..), Data (..), Money, MetaColumnData (..))

main :: IO ()
main = hspec $ do
  describe "driverName" $
    it "is mssql" $
      driverName `shouldBe` "mssql"

  describe "convertPlaceholders" $ do
    it "numbers the placeholders" $
      convertPlaceholders "SELECT * FROM t WHERE a = ? AND b IN (?, ?)"
        `shouldBe` ("SELECT * FROM t WHERE a = @P1 AND b IN (@P2, @P3)", 3)
    it "leaves a statement without placeholders as it is" $
      convertPlaceholders "SELECT 1" `shouldBe` ("SELECT 1", 0)
    it "skips string literals" $
      convertPlaceholders "SELECT '?', N'a''?', ? FROM t"
        `shouldBe` ("SELECT '?', N'a''?', @P1 FROM t", 1)
    it "skips quoted identifiers" $
      convertPlaceholders "SELECT [a?]]b], \"c?\"\"d\", ? FROM t"
        `shouldBe` ("SELECT [a?]]b], \"c?\"\"d\", @P1 FROM t", 1)
    it "skips line comments" $
      convertPlaceholders "SELECT ? -- what?\n, ?"
        `shouldBe` ("SELECT @P1 -- what?\n, @P2", 2)
    it "skips nested block comments" $
      convertPlaceholders "SELECT /* a? /* b? */ c? */ ?"
        `shouldBe` ("SELECT /* a? /* b? */ c? */ @P1", 1)
    it "keeps an unterminated literal" $
      convertPlaceholders "SELECT 'abc?" `shouldBe` ("SELECT 'abc?", 0)

  describe "isInsert" $ do
    it "is the first word, in any case" $ do
      isInsert "INSERT INTO t VALUES (1)" `shouldBe` True
      isInsert "insert t (a) values (?)" `shouldBe` True
      isInsert "Insert\tINTO t DEFAULT VALUES" `shouldBe` True
      isInsert "INSERT" `shouldBe` True
    it "skips white space, semicolons and comments" $ do
      isInsert "  \n; INSERT INTO t VALUES (1)" `shouldBe` True
      isInsert "-- add a row\nINSERT INTO t VALUES (1)" `shouldBe` True
      isInsert "/* a /* nested */ comment */ INSERT INTO t VALUES (1)" `shouldBe` True
    it "is not another statement" $ do
      isInsert "SELECT 'INSERT'" `shouldBe` False
      isInsert "UPDATE t SET a = 1" `shouldBe` False
      isInsert "INSERTED" `shouldBe` False
      isInsert "insert_rows" `shouldBe` False
      isInsert "-- INSERT\nSELECT 1" `shouldBe` False
      isInsert "/* INSERT */ SELECT 1" `shouldBe` False
      isInsert "" `shouldBe` False

  describe "defaultOptions" $
    it "does not keep the identity values, and is not in autocommit mode" $ do
      optLastInsertId defaultOptions `shouldBe` False
      optAutoCommit defaultOptions `shouldBe` False

  describe "decimal values" $ do
    it "round-trips" $
      mapM_ (\n -> bytesDecimal 0 (decimalBytes 16 n) `shouldBe` fromInteger n)
        [0, 1, -1, 255, 256, 10 ^ (37 :: Int), negate (10 ^ (37 :: Int))]
    it "applies the scale" $
      bytesDecimal 2 (decimalBytes 4 12345) `shouldBe` 123.45
    it "has the sign first, then little endian" $
      decimalBytes 4 (-258) `shouldBe` B.pack [0, 2, 1, 0, 0]

  describe "toParamValue'" $ do
    it "sends a finite decimal expansion as decimal" $
      typeOf (SqlRational 1.25) `shouldBe` "TIDecimalN 38 2"
    it "sends an integer as decimal(38,0) when it is larger than bigint" $
      typeOf (SqlInteger (2 ^ (70 :: Int))) `shouldBe` "TIDecimalN 38 0"
    it "sends 1/3 as float" $
      typeOf (SqlRational (1 / 3)) `shouldBe` "TIFltN8"
    it "sends NULL as nvarchar" $
      typeOf SqlNull `shouldBe` "TINVarChar 8000 (Collation 0 0)"

  describe "parseConnectionString" $ do
    let parse = either (error . ("parse: " ++)) id . parseConnectionString
    it "reads an ADO.NET connection string" $ do
      let cs = parse "Server=tcp:db.example.com,1444;Database=mydb;User Id=me;Password=p@ss;Encrypt=Strict;Connect Timeout=30;Application Name=app"
      (csHost cs, csPort cs, csDatabase cs, show (csAuthentication cs), csEncrypt cs, csConnectTimeout cs, csApplicationName cs)
        `shouldBe` ("db.example.com", 1444, "mydb", "SqlPassword \"me\" <hidden>", EncryptStrict, Just 30, "app")
      case csAuthentication cs of
        SqlPassword _ p -> p `shouldBe` "p@ss"
        _ -> expectationFailure "not SqlPassword"
    it "reads an ODBC connection string with braces" $ do
      let cs = parse "Driver={ODBC Driver 18 for SQL Server};Server=(local);UID=sa;PWD={a;b}}c};TrustServerCertificate=yes;"
      (csHost cs, csPort cs, csTrustServerCertificate cs) `shouldBe` ("localhost", 1433, True)
      case csAuthentication cs of
        SqlPassword u p -> (u, p) `shouldBe` ("sa", "a;b}c")
        _ -> expectationFailure "not SqlPassword"
    it "reads quoted values and spaces" $ do
      let cs = parse " Data Source = host ; Initial Catalog = 'my ''db''' ; ApplicationIntent=ReadOnly; Encrypt=False"
      (csHost cs, csDatabase cs, csApplicationIntent cs, csEncrypt cs) `shouldBe` ("host", "my 'db'", ReadOnly, EncryptOptional)
    it "rejects what is not supported" $ do
      let isLeft = either (const True) (const False)
      mapM_ (\s -> (s, isLeft (parseConnectionString s)) `shouldBe` (s, True))
        [ "Server=host\\SQLEXPRESS", "Integrated Security=SSPI", "Authentication=ActiveDirectoryDefault"
        , "MultipleActiveResultSets=True", "Foo=1", "Server", "Password='abc", "Port=x" ]

  describe "collationCodePage" $ do
    -- the LCID and flags (little endian on the wire) and the sort id
    let coll le sortId = Collation (byteSwap32 le) sortId
    it "uses the sort order of a SQL collation" $ do
      collationCodePage (coll 0x00d00409 52) `shouldBe` 1252  -- SQL_Latin1_General_CP1_CI_AS
      collationCodePage (coll 0x00d00409 42) `shouldBe` 850   -- SQL_Latin1_General_CP850_CI_AS
      collationCodePage (coll 0x00d00419 106) `shouldBe` 1251
    it "uses the locale of a Windows collation" $ do
      collationCodePage (coll 0x00d00411 0) `shouldBe` 932    -- Japanese_CI_AS
      collationCodePage (coll 0x00d10411 0) `shouldBe` 932    -- a variant (sort) of Japanese
      collationCodePage (coll 0x00d00804 0) `shouldBe` 936
      collationCodePage (coll 0x00d00404 0) `shouldBe` 950
      collationCodePage (coll 0x00d00c1a 0) `shouldBe` 1251   -- Serbian (Cyrillic)
      collationCodePage (coll 0x00d0081a 0) `shouldBe` 1250   -- Serbian (Latin)
      collationCodePage (coll 0x00d00439 0) `shouldBe` 1252   -- Hindi (Unicode only)
    it "uses UTF-8 with the UTF-8 flag" $
      collationCodePage (coll 0x04d00409 0) `shouldBe` 65001

  describe "decodeCodePage" $ do
    it "decodes Shift_JIS (CP932)" $
      decodeCodePage 932 (B.pack [0x93, 0xfa, 0x96, 0x7b, 0x8c, 0xea]) `shouldBe` Just "日本語"
    it "decodes UTF-8" $
      decodeCodePage 65001 "\xe6\x97\xa5" `shouldBe` Just "日"
    it "keeps the last character of CP1255" $
      decodeCodePage 1255 (B.pack [0xf9, 0xec, 0xe5, 0xed]) `shouldBe` Just "שלום"
    it "decodes CP1258" $
      decodeCodePage 1258 (B.pack [0xd0, 0xf4, 0x6e, 0x67, 0x80]) `shouldBe` Just "Đông€"
    it "replaces invalid bytes" $
      decodeCodePage 932 (B.pack [0x41, 0x82]) `shouldBe` Just "A\xfffd"

  describe "fromColumn" $ do
    it "reads NULL" $
      fromColumn TIIntN4 Nothing `shouldBe` SqlNull
    it "reads decimal" $
      fromColumn (TIDecimalN 10 3) (Just (lazy (decimalBytes 8 (-12345)))) `shouldBe` SqlRational (-12.345)
    it "reads NULL of every type" $
      mapM_ (\ti -> (show ti, fromColumn ti Nothing) `shouldBe` (show ti, SqlNull)) everyType
    it "reads the integer types" $ do
      let int ti n = fromColumn ti (toRawBytes ti (n :: Int))
      int TIInt1 255 `shouldBe` SqlInt32 255
      int TIIntN1 0 `shouldBe` SqlInt32 0
      int TIInt2 (-32768) `shouldBe` SqlInt32 (-32768)
      int TIIntN2 32767 `shouldBe` SqlInt32 32767
      int TIInt4 (-2147483648) `shouldBe` SqlInt32 (-2147483648)
      int TIIntN4 2147483647 `shouldBe` SqlInt32 2147483647
      int TIInt8 minBound `shouldBe` SqlInt64 minBound
      int TIIntN8 maxBound `shouldBe` SqlInt64 maxBound
    it "reads bit" $ do
      fromColumn TIBit (toRawBytes TIBit True) `shouldBe` SqlBool True
      fromColumn TIBitN (toRawBytes TIBitN False) `shouldBe` SqlBool False
    it "reads the floating point types" $ do
      fromColumn TIFlt4 (toRawBytes TIFlt4 (1.5 :: Float)) `shouldBe` SqlDouble 1.5
      fromColumn TIFltN4 (toRawBytes TIFltN4 (-0.25 :: Float)) `shouldBe` SqlDouble (-0.25)
      fromColumn TIFlt8 (toRawBytes TIFlt8 (1e300 :: Double)) `shouldBe` SqlDouble 1e300
      fromColumn TIFltN8 (toRawBytes TIFltN8 (-2.5 :: Double)) `shouldBe` SqlDouble (-2.5)
    it "reads money and smallmoney" $ do
      let money ti m = fromColumn ti (toRawBytes ti (m :: Money))
      money TIMoney8 922337203685477.5807 `shouldBe` SqlRational 922337203685477.5807
      money TIMoneyN8 (-922337203685477.5808) `shouldBe` SqlRational (-922337203685477.5808)
      money TIMoney4 214748.3647 `shouldBe` SqlRational 214748.3647
      money TIMoneyN4 (-214748.3648) `shouldBe` SqlRational (-214748.3648)
    it "reads decimal and numeric with their scale" $ do
      let n38 = 10 ^ (38 :: Int) - 1
      fromColumn (TIDecimalN 38 0) (Just (lazy (decimalBytes 16 n38))) `shouldBe` SqlRational (fromInteger n38)
      fromColumn (TINumericN 38 38) (Just (lazy (decimalBytes 16 (negate n38))))
        `shouldBe` SqlRational (negate (fromInteger n38) / 10 ^ (38 :: Int))
      fromColumn (TINumericN 5 0) (Just (lazy (decimalBytes 4 0))) `shouldBe` SqlRational 0
    it "reads datetime and smalldatetime" $ do
      let lt = LocalTime (fromGregorian 2024 2 29) (TimeOfDay 1 2 3)
      fromColumn TIDateTime8 (toRawBytes TIDateTime8 lt) `shouldBe` SqlLocalTime lt
      fromColumn TIDateTimeN8 (toRawBytes TIDateTimeN8 lt) `shouldBe` SqlLocalTime lt
      let lt' = LocalTime (fromGregorian 2079 6 6) (TimeOfDay 23 59 0)
      fromColumn TIDateTime4 (toRawBytes TIDateTime4 lt') `shouldBe` SqlLocalTime lt'
      fromColumn TIDateTimeN4 (toRawBytes TIDateTimeN4 lt') `shouldBe` SqlLocalTime lt'
    it "reads date, time, datetime2 and datetimeoffset" $ do
      let d = fromGregorian 9999 12 31
          t = TimeOfDay 23 59 59.9999999
          zt = ZonedTime (LocalTime (fromGregorian 1 1 1) (TimeOfDay 0 0 0)) (minutesToTimeZone (-720))
      fromColumn TIDate (toRawBytes TIDate d) `shouldBe` SqlLocalDate d
      fromColumn (TITime 7) (toRawBytes (TITime 7) t) `shouldBe` SqlLocalTimeOfDay t
      fromColumn (TITime 0) (toRawBytes (TITime 0) (TimeOfDay 1 2 3)) `shouldBe` SqlLocalTimeOfDay (TimeOfDay 1 2 3)
      fromColumn (TIDateTime2 7) (toRawBytes (TIDateTime2 7) (LocalTime d t)) `shouldBe` SqlLocalTime (LocalTime d t)
      fromColumn (TIDateTime2 3) (toRawBytes (TIDateTime2 3) (LocalTime d (TimeOfDay 1 2 3.456)))
        `shouldBe` SqlLocalTime (LocalTime d (TimeOfDay 1 2 3.456))
      case fromColumn (TIDateTimeOffset 7) (toRawBytes (TIDateTimeOffset 7) zt) of
        SqlZonedTime zt' -> (zonedTimeToLocalTime zt', zonedTimeZone zt') `shouldBe` (zonedTimeToLocalTime zt, zonedTimeZone zt)
        v -> expectationFailure (show v)
    it "reads uniqueidentifier in the mixed-endian layout" $
      fromColumn TIGUID (Just (LB.pack [0xff, 0x19, 0x96, 0x6f, 0x86, 0x8b, 0x11, 0xd0, 0xb4, 0x2d, 0x00, 0xc0, 0x4f, 0xc9, 0x64, 0xff]))
        `shouldBe` SqlString "6f9619ff-8b86-d011-b42d-00c04fc964ff"
    it "reads the Unicode types" $ do
      let utf16 = toRawBytes (TINVarChar 20 c0) ("日本 \x1F600" :: String)
      mapM_ (\ti -> fromColumn ti utf16 `shouldBe` SqlString "日本 \x1F600")
        [TINVarChar 20 c0, TINVarChar 0xffff c0, TINChar 20 c0, TINText 16 c0, TIXml Nothing]
    it "reads the binary types as bytes" $
      mapM_ (\ti -> fromColumn ti (Just (LB.pack [0, 1, 255])) `shouldBe` SqlByteString (B.pack [0, 1, 255]))
        [TIBinary 3, TIVarBinary 3, TIBigBinary 3, TIBigVarBinary 3, TIBigVarBinary 0xffff, TIImage 16]
    it "decodes the non-Unicode types with the code page of the collation" $ do
      let japanese = Collation (byteSwap32 0x00d00411) 0
          utf8 = Collation (byteSwap32 0x04d00409) 0
          sjis = Just (LB.pack [0x93, 0xfa, 0x96, 0x7b])
      mapM_ (\ti -> fromColumn ti sjis `shouldBe` SqlString "日本")
        [TIBigVarChar 10 japanese, TIBigVarChar 0xffff japanese, TIBigChar 4 japanese, TIText 16 japanese]
      fromColumn (TIBigVarChar 10 utf8) (Just "\xe6\x97\xa5") `shouldBe` SqlString "日"
    it "decodes a Unicode-only collation as CP1252" $ do
      -- Hindi_CI_AS
      let hindi = Collation (byteSwap32 0x00d00439) 0
      fromColumn (TIBigVarChar 10 hindi) (Just "ab\xe9") `shouldBe` SqlString "ab\xe9"
    it "keeps the bytes of the legacy char types (no collation)" $
      fromColumn (TIVarChar 10) (Just "ab") `shouldBe` SqlByteString "ab"
    it "reads sql_variant as the value it holds" $ do
      fromColumn (TIVariant 8016) (Just (LB.pack [0x38, 0, 7, 0, 0, 0])) `shouldBe` SqlInt32 7
      -- decimal(5, 2) 123.45
      fromColumn (TIVariant 8016) (Just (LB.pack ([0x6a, 2, 5, 2] ++ B.unpack (decimalBytes 4 12345)))) `shouldBe` SqlRational 123.45
      -- nvarchar(10) N'ab'
      fromColumn (TIVariant 8016) (Just (LB.pack [0xe7, 7, 10, 0, 0, 0, 0, 0, 0, 0x61, 0, 0x62, 0])) `shouldBe` SqlString "ab"
      fromColumn (TIVariant 8016) (Just (LB.pack [0x28, 0] <> lazyOf (toRawBytes TIDate (fromGregorian 2024 1 2))))
        `shouldBe` SqlLocalDate (fromGregorian 2024 1 2)

  describe "describeColumn" $ do
    let col flags ti name = MetaColumnData 0 flags ti Nothing name
        d ti = typeDescription ti
        tsz ti = (colType (d ti), colSize (d ti), colOctetLength (d ti), colDecDigits (d ti))
    it "reads the name and the nullability" $ do
      describeColumn (col 0x01 TIIntN4 "a") `shouldBe` ("a", (d TIIntN4) { colNullable = Just True })
      describeColumn (col 0x08 TIInt4 "b") `shouldBe` ("b", (d TIInt4) { colNullable = Just False })
      describeColumn (col 0x00 TIInt4 "日本") `shouldSatisfy` ((== "日本") . fst)
    it "describes the numeric types" $ do
      tsz TIBitN `shouldBe` (SqlBitT, Just 1, Just 1, Nothing)
      tsz TIIntN1 `shouldBe` (SqlTinyIntT, Just 3, Just 1, Nothing)
      tsz TIInt2 `shouldBe` (SqlSmallIntT, Just 5, Just 2, Nothing)
      tsz TIIntN4 `shouldBe` (SqlIntegerT, Just 10, Just 4, Nothing)
      tsz TIIntN8 `shouldBe` (SqlBigIntT, Just 19, Just 8, Nothing)
      tsz TIFltN4 `shouldBe` (SqlRealT, Just 24, Just 4, Nothing)
      tsz TIFltN8 `shouldBe` (SqlFloatT, Just 53, Just 8, Nothing)
      tsz (TIDecimalN 38 10) `shouldBe` (SqlDecimalT, Just 38, Nothing, Just 10)
      tsz (TINumericN 5 0) `shouldBe` (SqlNumericT, Just 5, Nothing, Just 0)
      tsz TIMoneyN8 `shouldBe` (SqlDecimalT, Just 19, Just 8, Just 4)
      tsz TIMoney4 `shouldBe` (SqlDecimalT, Just 10, Just 4, Just 4)
    it "describes the string and binary types" $ do
      let c = Collation 0 0
      tsz (TIBigVarChar 10 c) `shouldBe` (SqlVarCharT, Just 10, Just 10, Nothing)
      tsz (TIBigChar 3 c) `shouldBe` (SqlCharT, Just 3, Just 3, Nothing)
      tsz (TINVarChar 20 c) `shouldBe` (SqlWVarCharT, Just 10, Just 20, Nothing)
      tsz (TINChar 4 c) `shouldBe` (SqlWCharT, Just 2, Just 4, Nothing)
      tsz (TIBigVarBinary 8000) `shouldBe` (SqlVarBinaryT, Just 8000, Just 8000, Nothing)
      tsz (TIBigBinary 2) `shouldBe` (SqlBinaryT, Just 2, Just 2, Nothing)
    it "describes the (max) and the LOB types as long types" $ do
      let c = Collation 0 0
      map (colType . d) [TIBigVarChar 0xffff c, TIText 16 c] `shouldBe` [SqlLongVarCharT, SqlLongVarCharT]
      map (colType . d) [TINVarChar 0xffff c, TINText 16 c] `shouldBe` [SqlWLongVarCharT, SqlWLongVarCharT]
      map (colType . d) [TIBigVarBinary 0xffff, TIImage 16] `shouldBe` [SqlLongVarBinaryT, SqlLongVarBinaryT]
      map (colSize . d) [TIBigVarChar 0xffff c, TINVarChar 0xffff c, TIBigVarBinary 0xffff] `shouldBe` [Nothing, Nothing, Nothing]
    it "describes the date and time types with their precision" $ do
      tsz TIDate `shouldBe` (SqlDateT, Just 10, Nothing, Nothing)
      tsz (TITime 0) `shouldBe` (SqlTimeT, Just 8, Nothing, Just 0)
      tsz (TITime 7) `shouldBe` (SqlTimeT, Just 16, Nothing, Just 7)
      tsz (TIDateTime2 3) `shouldBe` (SqlTimestampT, Just 23, Nothing, Just 3)
      tsz (TIDateTimeOffset 7) `shouldBe` (SqlTimestampWithZoneT, Just 34, Nothing, Just 7)
      tsz TIDateTimeN8 `shouldBe` (SqlTimestampT, Just 23, Just 8, Just 3)
      tsz TIDateTime4 `shouldBe` (SqlTimestampT, Just 16, Just 4, Just 0)
    it "describes the other types" $ do
      tsz TIGUID `shouldBe` (SqlGUIDT, Just 36, Just 16, Nothing)
      colType (d (TIXml Nothing)) `shouldBe` SqlUnknownT "xml"
      colType (d (TIVariant 8016)) `shouldBe` SqlUnknownT "sql_variant"
    it "leaves the nullability unknown in typeDescription" $
      mapM_ (\ti -> colNullable (d ti) `shouldBe` Nothing) everyType
  where
    typeOf v = case toParamValue' v of
      ParamValue ti _ -> show ti
      _ -> "table"
    lazy = LB.fromStrict
    lazyOf = maybe LB.empty id
    c0 = Collation 0 0
    everyType =
      [ TIBit, TIBitN, TIInt1, TIInt2, TIInt4, TIInt8, TIIntN1, TIIntN2, TIIntN4, TIIntN8
      , TIMoney4, TIMoney8, TIMoneyN4, TIMoneyN8, TIDateTime4, TIDateTime8, TIDateTimeN4, TIDateTimeN8
      , TIFlt4, TIFlt8, TIFltN4, TIFltN8, TIGUID, TIDecimalN 10 2, TINumericN 10 2
      , TIChar 1, TIVarChar 1, TIBigChar 1 c0, TIBigVarChar 1 c0, TIText 16 c0
      , TINChar 2 c0, TINVarChar 2 c0, TINText 16 c0, TIXml Nothing
      , TIBinary 1, TIVarBinary 1, TIBigBinary 1, TIBigVarBinary 1, TIImage 16
      , TIVariant 8016, TIDate, TITime 7, TIDateTime2 7, TIDateTimeOffset 7 ]


-- | Equal as shown: the Eq of SqlValue converts values of different
-- constructors (SqlString "1" == SqlInt32 1), which would hide a value read
-- as the wrong type.
shouldBe :: (HasCallStack, Show a) => a -> a -> Expectation
shouldBe a b = show a `H.shouldBe` show b
infix 1 `shouldBe`
