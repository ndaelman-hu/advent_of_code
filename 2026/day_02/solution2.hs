import Data.List (sortOn, elemIndex)
import Data.Maybe (mapMaybe)

main :: IO ()
main = do
 contents <- fmap lines . readFile $ "input.txt"
 let converted = mapMaybe (`lookup` colourTable) . sortOn (`elemIndex` "rvbgyo") . head $ contents
 print . foldl acrueDist 0 $ converted

acrueDist :: Int -> Int -> Int
acrueDist s e = s + compDist s e

compDist :: Int -> Int -> Int
compDist s e = let d = (e - s) `mod` 6
 in if d == 0 then 6 else d 

colourTable = zip ['r','o','y','g','b','v'] [0..6]
