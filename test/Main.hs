module Main (main) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import Test.Hspec

import Database.HDBC (SqlValue (..))
import Database.HDBC.MSSQL (driverName)
import Database.HDBC.MSSQL.Internal.Placeholder
import Database.HDBC.MSSQL.Internal.Value
import Database.MSSQLServer.Query.Param (ParamValue (..))
import Database.Tds.Message (TypeInfo (..))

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
