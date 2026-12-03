module Day03.Day03_1 where


process :: [String] -> Int
process lines = 

perLine :: [String] -> Int
perLine (x:xs) = perPiece x 0 + perLine xs
perLine [] = 

perPiece :: String -> Int -> Int
perPiece (x:xs) index
    | x == '#' = getCombos (drop start line) 

getCombos :: String -> [Int]
getCombos line start = getCombos () 0