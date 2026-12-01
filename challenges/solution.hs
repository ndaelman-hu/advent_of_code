import Data.Foldable (maximumBy)
import Text.Parsec
import Text.Parsec.Text

maximumIndex :: [Int] -> Int
maximumIndex xs = fst $ maximumBy snd [(i, x) | i <- [0..], x <- xs]

posMaxCumSum :: [Int] -> Int
posMaxCumSum = maximumIndex . scanl (+) 0

buildReverse :: [a] -> [a] -> [a]
buildReverse old (x:ys) = x:old ys
buildReverse old [] = old

flipList = cata (buildReverse [])

compute :: [Int] -> [Int]
compute xs = flipiList . (take n xs) . flipList . (take n xs)
  where n = posMaxCumSum xs

parser :: Parser [Int]
parser = read <$> sepBy space digit
