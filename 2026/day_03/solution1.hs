import Data.List (findIndices,tails)

main :: IO ()
main = do
  contents <- readFile $ "input.txt"
  let parsedContents = init . tails . toCoord . lines $ contents 
  print . sum . map (\xs -> solution (head xs) (tail xs)) $ parsedContents

solution :: (Int,Int) -> [(Int,Int)] -> Int
solution ref xs = let
  rb_corners = [(x,y) | x <- rightSect ref xs, y <- downSect ref xs]  -- right and bottom corners
  sq_corners = filter (\(x,y) -> fst x - fst ref == snd y - snd ref) rb_corners
  br_corners = [x == y | sq_corner <- sq_corners, x <- rightSect (snd sq_corner) xs, y <- downSect (fst sq_corner) xs] -- bottom-right corners
  in length . filter (==True) $ br_corners 

interSection :: ((Int,Int) -> (Int,Int) -> Bool) -> (Int,Int) -> [(Int,Int)] -> [(Int,Int)]
interSection f ref = filter (f ref)

rightSect = interSection (\x y -> fst x <  fst y && snd x == snd y) -- convention: index starts left
downSect  = interSection (\x y -> fst x == fst y && snd x <  snd y) -- convention: index starts at the top

toCoord :: [[Char]] -> [(Int,Int)]
toCoord cs = let
  xss = findIndices (=='#') <$> cs -- [[Int]]
  in concat $ zipWith (\as b -> [(a,b) | a <- as]) xss [0..] 
