-- | The placeholder tests of HDBC-postgresql, for the conversion to the
-- parameters of sp_executesql.
module SpecificDBTests where
import Database.HDBC.MSSQL.Internal.Placeholder (convertPlaceholders)
import Test.HUnit

testp :: String -> String -> Test
testp inp expected = TestCase $ assertEqual "" expected (fst (convertPlaceholders inp))

tests :: Test
tests = TestList
        [TestLabel "empty" (testp "" ""),
         TestLabel "simple" (testp "SELECT a from b WHERE c = ?"
                                   "SELECT a from b WHERE c = @P1"),
         TestLabel "multi" (testp "INSERT INTO foo VALUES (?,?)"
                                  "INSERT INTO foo VALUES (@P1,@P2)"),
         TestLabel "literal" (testp "INSERT INTO foo VALUES ('?', '''?')"
                                    "INSERT INTO foo VALUES ('?', '''?')"),
         -- without the backslash escape of PostgreSQL ('?\'?'), which T-SQL does not have
         TestLabel "torture"
           (testp "-- really?\n-- yes'?\nINSERT INTO ? VALUES ('', ?, \"?asd\", '?''?', /* foo? */ /* foo /* bar */ ? */ ?)"
                  "-- really?\n-- yes'?\nINSERT INTO @P1 VALUES ('', @P2, \"?asd\", '?''?', /* foo? */ /* foo /* bar */ ? */ @P3)")
           ]
