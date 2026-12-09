module Main (main) where

import Control.Exception (finally)
import Control.Monad (unless)
import System.Environment (lookupEnv, setEnv)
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
  counts <- cleanup >> runTestTT tests
  -- Again in autocommit mode (optAutoCommit), but for the tests that roll
  -- back (runRawErrorTest rolls back a table created before the error): a
  -- statement there is committed at once, as in HDBC drivers without
  -- transactions (transactions of the mode are tested in test-integration).
  putStrLn "\nIn autocommit mode (optAutoCommit):"
  setEnv "MSSQL_AUTOCOMMIT" "1"
  counts' <- cleanup >> runTestTT (withoutLabels ["runRawErrorTest", "basicTransactions", "withTransaction"] tests)
  unless (all (\c -> errors c == 0 && failures c == 0) [counts, counts']) exitFailure

-- | Tables left by an interrupted run.
cleanup :: IO ()
cleanup = do
  dbh <- connectDB
  mapM_ (\t -> runRaw dbh ("IF OBJECT_ID('" ++ t ++ "') IS NOT NULL DROP TABLE " ++ t))
    ["hdbctest1", "hdbctest2", "hdbctesttime", "valid1", "valid2"]
  commit dbh `finally` disconnect dbh

withoutLabels :: [String] -> Test -> Test
withoutLabels ls (TestList ts) = TestList [ withoutLabels ls t | t <- ts, not (labelled t) ]
  where labelled (TestLabel l _) = l `elem` ls
        labelled _ = False
withoutLabels ls (TestLabel l t) = TestLabel l (withoutLabels ls t)
withoutLabels _ t = t
