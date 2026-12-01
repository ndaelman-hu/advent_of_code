-- | Day NN: what both parts share (input type and parser).
module Common where

import AoC
import Text.Parsec

type Input = [Int]

input :: Parser Input
input = linesOf int
