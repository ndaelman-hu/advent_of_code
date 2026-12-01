import qualified Data.Map as M
import Data.List (sortOn)

main :: IO ()
main = do
  contents <- readFile "input.txt"
  let parsedContents = read <$> lines contents
  print . gauge . paramMin 3 . foldl' count M.empty $ parsedContents

count :: M.Map Int Int -> Int -> M.Map Int Int
count m c = M.insertWith (+) c 1 m

paramMin :: Int -> M.Map Int Int -> [(Int,Int)]
paramMin n m = take n . sortOn snd . M.toList $ m -- sorted desc

gauge :: [(Int,Int)] -> Int
gauge xs = foldl' (*) 1 $ map fst xs
