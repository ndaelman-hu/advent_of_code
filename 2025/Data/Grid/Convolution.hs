module Data.Grid.Convolution
  ( Window
  , autoConvolute
  , countMatches
  , convolute
  , getWindow
  , neighbors4
  , neighbors8
  , omitBounds
  , includeBounds
  ) where

import Data.Grid (Grid, get, dimensions)
import Data.Array (bounds, (!), array)
import qualified Data.Array as A

-- | A window is a small grid centered around a position
type Window a = [[Maybe a]]

-- | Get a 3x3 window centered at (row, col)
getWindow :: Grid a -> (Int, Int) -> Window a
getWindow grid (r, c) =
  [[get grid (r+dr, c+dc) | dc <- [-1..1]] | dr <- [-1..1]]

-- | Convolute over a grid with a predicate function on windows
-- Returns a list of positions where the predicate is True
convolute :: (Window a -> Bool) -> Grid a -> [(Int, Int)]
convolute predicate grid =
  [pos | pos <- A.indices grid, predicate (getWindow grid pos)]

-- | Auto-convolute: apply a function to each window and produce a new grid
-- The boundary handler is a placeholder (we always use Maybe for out-of-bounds)
-- The collapse function takes a window and produces a result
autoConvolute :: a -> (Window b -> c) -> Grid b -> Grid c
autoConvolute _boundHandler collapse grid =
  array (bounds grid) [(pos, collapse (getWindow grid pos)) | pos <- A.indices grid]

-- | Count matches: helper to count windows matching a predicate
countMatches :: a -> (Window b -> Bool) -> Grid b -> Int
countMatches _boundHandler predicate grid =
  length $ filter (predicate . getWindow grid) (A.indices grid)

-- | Boundary handler: out-of-bounds cells become Nothing (no-op, already done by getWindow)
omitBounds :: ()
omitBounds = ()

-- | Boundary handler placeholder
includeBounds :: ()
includeBounds = ()

-- | Get 4-directional neighbors (up, down, left, right)
neighbors4 :: (Int, Int) -> [(Int, Int)]
neighbors4 (r, c) = [(r-1,c), (r+1,c), (r,c-1), (r,c+1)]

-- | Get 8-directional neighbors (including diagonals)
neighbors8 :: (Int, Int) -> [(Int, Int)]
neighbors8 (r, c) =
  [(r+dr, c+dc) | dr <- [-1..1], dc <- [-1..1], (dr, dc) /= (0, 0)]
