-- | Shared helpers for the 2026 solutions.
module AoC
  ( Parser
  , run
  , int
  , linesOf
  , grid
  ) where

import Data.Grid (Grid, fromLists)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPrint, stderr)
import Text.Parsec
import Text.Parsec.String (Parser, parseFromFile)

-- | Parse the input file and print the answer.
-- The file is the first command-line argument if there is one, else the default:
--
-- > cabal run d01s1                            -- day_01/input.txt
-- > cabal run d01s1 -- day_01/input.test.txt   -- the example
run :: Show b => FilePath -> Parser a -> (a -> b) -> IO ()
run def parser solve = do
  args <- getArgs
  let file = case args of
        (f : _) -> f
        [] -> def
  parsed <- parseFromFile (parser <* eof) file
  case parsed of
    Left e -> hPrint stderr e >> exitFailure
    Right x -> print (solve x)

-- | A decimal integer with an optional minus sign.
int :: Parser Int
int = do
  sign <- option id (negate <$ char '-')
  sign . read <$> many1 digit

-- | One item per line; a final newline is optional.
linesOf :: Parser a -> Parser [a]
linesOf p = p `sepEndBy` newline

-- | A rectangular character grid, indexed (row, col) from (0, 0).
grid :: Parser (Grid Char)
grid = fromLists <$> many1 (noneOf "\n") `sepEndBy1` newline
