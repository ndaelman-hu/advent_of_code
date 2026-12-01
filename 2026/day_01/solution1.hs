import qualified Data.Map as M
import Data.List (sortOn)
import Data.Ord (Down(..))

main :: IO ()
main = do
  contents <- readFile "input.txt"
  let parsedContents = read <$> lines contents
  print . gauge . paramMax 3 . foldl' count M.empty $ parsedContents

count :: M.Map Int Int -> Int -> M.Map Int Int
count m c = M.insertWith (+) c 1 m

paramMax :: Int -> M.Map Int Int -> [(Int,Int)]
paramMax n m = take n . sortOn (Down . snd) . M.toList $ m -- sorted desc

gauge :: [(Int,Int)] -> Int
gauge xs = foldl' (*) 1 $ map fst xs
