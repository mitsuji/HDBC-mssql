{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import Test.Hspec

import Database.HDBC (SqlValue (..))
import Database.HDBC.MSSQL
import Data.Word (byteSwap32)
import Database.HDBC.MSSQL.Internal.CodePage
import Database.HDBC.MSSQL.Internal.Placeholder
import Database.HDBC.MSSQL.Internal.Value
import Database.MSSQLServer.Query.Param (ParamValue (..))
import Database.Tds.Message (TypeInfo (..), Collation (..))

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
  where
    typeOf v = case toParamValue' v of
      ParamValue ti _ -> show ti
      _ -> "table"
    lazy = LB.fromStrict
