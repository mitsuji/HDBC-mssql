module Main (main) where

import Test.Hspec

import Database.HDBC.MSSQL (driverName)

main :: IO ()
main = hspec $
  describe "Database.HDBC.MSSQL" $
    it "is the mssql driver" $
      driverName `shouldBe` "mssql"
