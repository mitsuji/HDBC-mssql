module Main (main) where

import Control.Exception (finally)
import Control.Monad (unless)
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import Database.HDBC
import Test.HUnit

import SpecificDB (connectDB)
import Tests
import TestUtils

main :: IO ()
main = do
  mhost <- lookupEnv "MSSQL_HOST"
  case mhost of
    Nothing -> putStrLn "MSSQL_HOST is not set; skipping the common HDBC tests" >> exitSuccess
    Just _ -> return ()
  printDBInfo
  -- tables left by an interrupted run
  dbh <- connectDB
  mapM_ (\t -> runRaw dbh ("IF OBJECT_ID('" ++ t ++ "') IS NOT NULL DROP TABLE " ++ t))
    ["hdbctest1", "hdbctest2", "hdbctesttime", "valid1", "valid2"]
  commit dbh `finally` disconnect dbh
  counts <- runTestTT tests
  unless (errors counts == 0 && failures counts == 0) exitFailure
