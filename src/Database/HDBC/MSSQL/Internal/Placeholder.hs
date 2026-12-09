-- | Rewriting of the HDBC placeholders (@?@) into the named parameters of
-- @sp_executesql@ (@\@P1@, @\@P2@, ...).
module Database.HDBC.MSSQL.Internal.Placeholder
  ( convertPlaceholders
  , paramName
  , isInsert
  ) where

import Data.Char (isAlphaNum, isSpace, toUpper)

-- | Replace each @?@ outside string literals, quoted identifiers and
-- comments with @\@P1@, @\@P2@, ...; the result and the number of
-- placeholders.
--
-- Skipped: @\'...\'@ (also @N\'...\'@; @\'\'@ inside), @"..."@ (@""@ inside),
-- @[...]@ (@]]@ inside), @-- ...@ to the end of the line, and @/* ... */@
-- (nested, as in T-SQL).
convertPlaceholders :: String -> (String, Int)
convertPlaceholders = go 0
  where
    go :: Int -> String -> (String, Int)
    go n s = case s of
      [] -> ([], n)
      '?' : rest -> prefix (paramName (n + 1)) (go (n + 1) rest)
      '\'' : rest -> quoted '\'' '\'' rest
      '"' : rest -> quoted '"' '"' rest
      '[' : rest -> quoted '[' ']' rest
      '-' : '-' : rest -> let (c, rest') = break (== '\n') rest
                          in prefix ("--" ++ c) (go n rest')
      '/' : '*' : rest -> let (c, rest') = blockComment (1 :: Int) rest
                          in prefix ("/*" ++ c) (go n rest')
      c : rest -> prefix [c] (go n rest)
      where
        -- up to and including the closing quote; a doubled one is part of it
        quoted open close rest =
          let (q, rest') = untilClose close rest
          in prefix (open : q) (go n rest')

    untilClose :: Char -> String -> (String, String)
    untilClose close s = case s of
      [] -> ([], [])
      c : d : rest | c == close && d == close -> let (q, r) = untilClose close rest in (c : d : q, r)
      c : rest | c == close -> ([c], rest)
               | otherwise -> let (q, r) = untilClose close rest in (c : q, r)

    blockComment :: Int -> String -> (String, String)
    blockComment depth s = case s of
      [] -> ([], [])
      '*' : '/' : rest
        | depth == 1 -> ("*/", rest)
        | otherwise -> let (c, r) = blockComment (depth - 1) rest in ("*/" ++ c, r)
      '/' : '*' : rest -> let (c, r) = blockComment (depth + 1) rest in ("/*" ++ c, r)
      c : rest -> let (c', r) = blockComment depth rest in (c : c', r)

    prefix p (s, n) = (p ++ s, n)

-- | The name of the n-th parameter (from 1): @\@P1@.
paramName :: Int -> String
paramName i = "@P" ++ show i

-- | Whether a statement is an @INSERT@: its first word, after white space,
-- semicolons and comments.
isInsert :: String -> Bool
isInsert s = case s of
  c : rest | isSpace c || c == ';' -> isInsert rest
  '-' : '-' : rest -> isInsert (dropWhile (/= '\n') rest)
  '/' : '*' : rest -> isInsert (afterComment (1 :: Int) rest)
  _ -> let (w, rest) = splitAt 6 s
       in map toUpper w == "INSERT" && case rest of
            c : _ -> not (isAlphaNum c || c == '_' || c == '@' || c == '#' || c == '$')
            [] -> True
  where
    afterComment depth t = case t of
      [] -> []
      '*' : '/' : rest | depth == 1 -> rest
                       | otherwise -> afterComment (depth - 1) rest
      '/' : '*' : rest -> afterComment (depth + 1) rest
      _ : rest -> afterComment depth rest
