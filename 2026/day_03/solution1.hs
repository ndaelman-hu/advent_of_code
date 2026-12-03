import Data.List (findIndices,tails)

main :: IO ()
main = do
  contents <- readFile $ "input.test1.txt"
  let parsedContents = init . tails . toCoord . lines $ contents 
  print . map (\xs -> solution (head xs) (tail xs)) $ parsedContents

solution :: (Int,Int) -> [(Int,Int)] -> Int
solution ref xs = let
  rb_corners = [(x,y) | x <- rightSect ref xs, y <- downSect ref xs] -- right and bottom corners
  br_corners = [x == y | rb_corner <- rb_corners, x <- rightSect (snd rb_corner) xs, y <- downSect (fst rb_corner) xs] -- bottom-right corners
  in length . filter (==True) $ br_corners 

interSection :: ((Int,Int) -> (Int,Int) -> Bool) -> (Int,Int) -> [(Int,Int)] -> [(Int,Int)]
interSection f ref = filter (f ref)

rightSect = interSection (\x y -> fst x <  fst y && snd x == snd y) -- convention: index starts left
downSect  = interSection (\x y -> fst x == fst y && snd x <  snd y) -- convention: index starts at the top

toCoord :: [[Char]] -> [(Int,Int)]
toCoord cs = let
  xs = findIndices (=='#') <$> cs -- [[Int]]
  ys = findIndices (/=[]) xs   -- [Int]
  in [(xx,y) | x <- xs, xx <- x, y <- ys]
