{-# LANGUAGE ScopedTypeVariables #-}
-- | Conversion between 'SqlValue' and the values of TDS: parameters and
-- columns, and the description of a column ('SqlColDesc').
module Database.HDBC.MSSQL.Internal.Value
  ( toParam
  , toParamValue'
  , fromColumn
  , describeColumn
  , typeDescription
  , decimalBytes
  , bytesDecimal
  ) where

import Data.Bits ((.&.), shiftL, shiftR)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import Data.Int (Int32, Int64)
import Data.Proxy (Proxy (..))
import Data.Ratio (denominator, numerator, (%))
import qualified Data.Text as T
import Data.Time (Day, LocalTime, TimeOfDay, ZonedTime (..), LocalTime (..), fromGregorian)
import qualified Data.UUID.Types as UUID
import Data.Word (Word8, Word16)

import Database.HDBC (SqlValue (..))
import Database.HDBC.ColTypes (SqlColDesc (..), SqlTypeId (..))
import Database.MSSQLServer.Query.Param (Param (..), ParamValue (..), ToParam (..))
import Database.Tds.Message

import Database.HDBC.MSSQL.Internal.CodePage (collationCodePage, decodeCodePage)
import Database.HDBC.MSSQL.Internal.Placeholder (paramName)


-- | The n-th parameter (from 1) of a statement.
toParam :: Int -> SqlValue -> Param
toParam i v = Param (T.pack (paramName i)) False (toParamValue' v)

-- | The TDS type and value of a 'SqlValue'.
--
-- Strings are @nvarchar@, byte strings @varbinary@, exact numbers @bigint@
-- or @decimal(38, s)@, and 'SqlNull' is a NULL @nvarchar(4000)@ (converted
-- implicitly by the server to the type of the column, except to binary
-- types).
toParamValue' :: SqlValue -> ParamValue
toParamValue' v = case v of
  SqlString s -> toParamValue (T.pack s)
  SqlByteString b -> toParamValue b
  SqlWord32 w -> toParamValue (fromIntegral w :: Int64)
  SqlWord64 w -> integerParam (toInteger w)
  SqlInt32 i -> toParamValue (i :: Int32)
  SqlInt64 i -> toParamValue (i :: Int64)
  SqlInteger i -> integerParam i
  SqlChar c -> toParamValue (T.singleton c)
  SqlBool b -> toParamValue b
  SqlDouble d -> toParamValue d
  SqlRational r -> rationalParam r
  SqlLocalDate d -> toParamValue (d :: Day)
  SqlLocalTimeOfDay t -> toParamValue (t :: TimeOfDay)
  -- no time-with-time-zone type: datetimeoffset on 1900-01-01
  SqlZonedLocalTimeOfDay t tz -> toParamValue (ZonedTime (LocalTime (fromGregorian 1900 1 1) t) tz)
  SqlLocalTime t -> toParamValue (t :: LocalTime)
  SqlZonedTime t -> toParamValue t
  SqlUTCTime t -> toParamValue t
  SqlDiffTime d -> rationalParam (toRational d)
  SqlPOSIXTime t -> rationalParam (toRational t)
  SqlEpochTime i -> integerParam i
  SqlTimeDiff i -> integerParam i
  SqlNull -> nullParamValue (Proxy :: Proxy T.Text)

integerParam :: Integer -> ParamValue
integerParam i
  | toInteger (minBound :: Int64) <= i && i <= toInteger (maxBound :: Int64) = toParamValue (fromInteger i :: Int64)
  | otherwise = rationalParam (fromInteger i)

-- | @decimal(38, s)@ when the number has a finite decimal expansion that
-- fits, @float@ otherwise.
rationalParam :: Rational -> ParamValue
rationalParam r = case decimalScale (denominator r) of
  Just s | s <= 38, abs n < 10 ^ (38 :: Int) ->
    let ti = TIDecimalN 38 (fromIntegral s)
    in ParamValue ti (Just (LB.fromStrict (decimalBytes 16 n)))
    where n = numerator r * 10 ^ s `div` denominator r
  _ -> toParamValue (fromRational r :: Double)
  where
    -- the scale of d = 2^a 5^b: max a b
    decimalScale :: Integer -> Maybe Int
    decimalScale d = let (a, d') = factor 2 d 0
                         (b, d'') = factor 5 d' 0
                     in if d'' == 1 then Just (max a b) else Nothing
    factor p d k | d `mod` p == 0 = factor p (d `div` p) (k + 1)
                 | otherwise = (k :: Int, d)

-- | The value of a decimal: sign (1: positive) and the absolute value in
-- little endian, of the given length.
decimalBytes :: Int -> Integer -> B.ByteString
decimalBytes len n = B.pack (sign : [ fromIntegral ((abs n `shiftR` (8 * k)) .&. 0xff) | k <- [0 .. len - 1] ])
  where
    sign = if n < 0 then 0 else 1

-- | The inverse of 'decimalBytes' with a scale.
bytesDecimal :: Word8 -> B.ByteString -> Rational
bytesDecimal scale bs = case B.uncons bs of
  Nothing -> error "bytesDecimal: empty value"
  Just (sign, mag) ->
    let n = B.foldr (\b acc -> acc `shiftL` 8 + toInteger b) 0 mag
    in (if sign == 0 then negate n else n) % (10 ^ scale)


-- | The value of a column.
fromColumn :: TypeInfo -> RawBytes -> SqlValue
fromColumn _ Nothing = SqlNull
fromColumn ti rb@(Just bs) = case ti of
  TINull -> SqlNull
  TIBit -> SqlBool $! dat
  TIBitN -> SqlBool $! dat
  TIInt1 -> int32
  TIInt2 -> int32
  TIInt4 -> int32
  TIIntN1 -> int32
  TIIntN2 -> int32
  TIIntN4 -> int32
  TIInt8 -> int64
  TIIntN8 -> int64
  TIMoney4 -> money
  TIMoney8 -> money
  TIMoneyN4 -> money
  TIMoneyN8 -> money
  TIDateTime4 -> localTime
  TIDateTime8 -> localTime
  TIDateTimeN4 -> localTime
  TIDateTimeN8 -> localTime
  TIFlt4 -> float
  TIFltN4 -> float
  TIFlt8 -> SqlDouble $! dat
  TIFltN8 -> SqlDouble $! dat
  TIGUID -> SqlString $! UUID.toString (dat :: UUID.UUID)
  TIDecimalN _ s -> SqlRational $! bytesDecimal s strict
  TINumericN _ s -> SqlRational $! bytesDecimal s strict
  -- non-Unicode strings, in the code page of the collation
  TIChar _ -> bytes
  TIVarChar _ -> bytes
  TIBigChar _ c -> chars c
  TIBigVarChar _ c -> chars c
  TIText _ c -> chars c
  TINChar _ _ -> text
  TINVarChar _ _ -> text
  TINText _ _ -> text
  TIXml _ -> text
  TIBinary _ -> bytes
  TIVarBinary _ -> bytes
  TIBigBinary _ -> bytes
  TIBigVarBinary _ -> bytes
  TIImage _ -> bytes
  TIUdt{} -> bytes
  TIVariant _ -> uncurry fromColumn (unwrapVariant ti rb)
  TIDate -> SqlLocalDate $! dat
  TITime _ -> SqlLocalTimeOfDay $! dat
  TIDateTime2 _ -> localTime
  TIDateTimeOffset _ -> SqlZonedTime $! dat
  where
    dat :: Data a => a
    dat = fromRawBytes ti rb
    strict = LB.toStrict bs
    int32 = SqlInt32 $! fromIntegral (dat :: Int)
    int64 = SqlInt64 $! fromIntegral (dat :: Int)
    money = SqlRational $! toRational (dat :: Money)
    localTime = SqlLocalTime $! dat
    float = SqlDouble $! realToFrac (dat :: Float)
    bytes = SqlByteString $! strict
    chars c = case decodeCodePage (collationCodePage c) strict of
      Just t -> SqlString $! T.unpack t
      Nothing -> bytes
    text = SqlString $! T.unpack (dat :: T.Text)


-- | The name and the description of a column of a result.
describeColumn :: MetaColumnData -> (String, SqlColDesc)
describeColumn (MetaColumnData _ flags ti _ name) =
  (T.unpack name, (typeDescription ti) { colNullable = Just (flags .&. 0x01 /= 0) })

-- | The description of a type (nullability unknown).
typeDescription :: TypeInfo -> SqlColDesc
typeDescription ti = case ti of
  TINull -> desc (SqlUnknownT "null") Nothing Nothing Nothing
  TIBit -> bit
  TIBitN -> bit
  TIInt1 -> tinyint
  TIIntN1 -> tinyint
  TIInt2 -> smallint
  TIIntN2 -> smallint
  TIInt4 -> int
  TIIntN4 -> int
  TIInt8 -> bigint
  TIIntN8 -> bigint
  TIMoney4 -> smallmoney
  TIMoneyN4 -> smallmoney
  TIMoney8 -> money
  TIMoneyN8 -> money
  TIDateTime4 -> smalldatetime
  TIDateTimeN4 -> smalldatetime
  TIDateTime8 -> datetime
  TIDateTimeN8 -> datetime
  TIFlt4 -> real
  TIFltN4 -> real
  TIFlt8 -> float
  TIFltN8 -> float
  TIGUID -> desc SqlGUIDT (Just 36) (Just 16) Nothing
  TIDecimalN p s -> desc SqlDecimalT (Just (fromIntegral p)) Nothing (Just (fromIntegral s))
  TINumericN p s -> desc SqlNumericT (Just (fromIntegral p)) Nothing (Just (fromIntegral s))
  TIChar n -> chars SqlCharT (fromIntegral n)
  TIVarChar n -> chars SqlVarCharT (fromIntegral n)
  TIBigChar n _ -> chars SqlCharT n
  TIBigVarChar n _ -> chars SqlVarCharT n
  TIText _ _ -> desc SqlLongVarCharT Nothing Nothing Nothing
  TINChar n _ -> wchars SqlWCharT n
  TINVarChar n _ -> wchars SqlWVarCharT n
  TINText _ _ -> desc SqlWLongVarCharT Nothing Nothing Nothing
  TIBinary n -> binary SqlBinaryT (fromIntegral n)
  TIVarBinary n -> binary SqlVarBinaryT (fromIntegral n)
  TIBigBinary n -> binary SqlBinaryT n
  TIBigVarBinary n -> binary SqlVarBinaryT n
  TIImage _ -> desc SqlLongVarBinaryT Nothing Nothing Nothing
  TIXml _ -> desc (SqlUnknownT "xml") Nothing Nothing Nothing
  TIUdt _ _ _ tn _ -> desc (SqlUnknownT (T.unpack tn)) Nothing Nothing Nothing
  TIVariant _ -> desc (SqlUnknownT "sql_variant") Nothing Nothing Nothing
  TIDate -> desc SqlDateT (Just 10) Nothing Nothing
  TITime s -> desc SqlTimeT (Just (8 + fraction s)) Nothing (Just (fromIntegral s))
  TIDateTime2 s -> desc SqlTimestampT (Just (19 + fraction s)) Nothing (Just (fromIntegral s))
  TIDateTimeOffset s -> desc SqlTimestampWithZoneT (Just (26 + fraction s)) Nothing (Just (fromIntegral s))
  where
    desc t size octets digits = SqlColDesc t size octets digits Nothing
    bit = desc SqlBitT (Just 1) (Just 1) Nothing
    tinyint = desc SqlTinyIntT (Just 3) (Just 1) Nothing
    smallint = desc SqlSmallIntT (Just 5) (Just 2) Nothing
    int = desc SqlIntegerT (Just 10) (Just 4) Nothing
    bigint = desc SqlBigIntT (Just 19) (Just 8) Nothing
    smallmoney = desc SqlDecimalT (Just 10) (Just 4) (Just 4)
    money = desc SqlDecimalT (Just 19) (Just 8) (Just 4)
    smalldatetime = desc SqlTimestampT (Just 16) (Just 4) (Just 0)
    datetime = desc SqlTimestampT (Just 23) (Just 8) (Just 3)
    real = desc SqlRealT (Just 24) (Just 4) Nothing
    float = desc SqlFloatT (Just 53) (Just 8) Nothing
    -- (max) types: 0xffff
    chars, wchars, binary :: SqlTypeId -> Word16 -> SqlColDesc
    chars t n | n == 0xffff = desc SqlLongVarCharT Nothing Nothing Nothing
              | otherwise = desc t (Just (fromIntegral n)) (Just (fromIntegral n)) Nothing
    wchars t n | n == 0xffff = desc SqlWLongVarCharT Nothing Nothing Nothing
               | otherwise = desc t (Just (fromIntegral n `div` 2)) (Just (fromIntegral n)) Nothing
    binary t n | n == 0xffff = desc SqlLongVarBinaryT Nothing Nothing Nothing
               | otherwise = desc t (Just (fromIntegral n)) (Just (fromIntegral n)) Nothing
    fraction :: Word8 -> Int
    fraction s = if s == 0 then 0 else fromIntegral s + 1
