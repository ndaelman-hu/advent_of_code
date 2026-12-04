
checkPass Int -> [Bar] -> Bool
checkPass n bs = let
  cs = splitIn bs  
  co = checkOrdered bs
  cc = checkConflict . transpose $ bs
  in and $ concat co cc 

checkConflict :: [Bar] -> Bool -- this requires a transposed list
checkConflict bs = all (==head bs) bs -- presumes that '?' always matches True 

checkOrdered :: [Bar] -> Bool
checkOrdered bs = filter (==True) $ zipWith (<=) bs (tail bs)

splitIn :: Int -> [A] -> [[A]]
splitIn n xs = let ys

padTill :: Int -> [Bar] -> [Bar]
padTill n bs = if length bs < n then padTill n bs ++ ['?'] else bs

data Bar
