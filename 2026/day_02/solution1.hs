main :: IO ()
main = do
 contents <- fmap lines . readFile $ "input.txt"
 print . foldl (\x y -> x + compDist x y) 0 . map toMod . head $ contents

compDist :: Int -> Int -> Int
compDist s e = let d = (e - s) `mod` 6
 in if d == 0 then 6 else d 

toMod :: Char -> Int
toMod 'r' = 0
toMod 'o' = 1
toMod 'y' = 2
toMod 'g' = 3
toMod 'b' = 4
toMod 'v' = 5
