module Day03.Day03_2 where
import Data.List (elemIndices)

process :: [String] -> Int
process lines = parseRects (linemaker lines)
        
linemaker :: [String]  ->[[Int]]
linemaker lines =  map (elemIndices '#') lines 
    
parseRects :: [[Int]]  -> Int
parseRects whole@(x:rem) = (helper whole x)  + (parseRects rem )
parseRects [] = 0

helper :: [[Int]]  -> [Int]   -> Int
helper whole line@(x:rem) = (calculate line whole )  + (helper whole rem )
helper _ [] = 0

calculate :: [Int]  -> [[Int]] -> Int 
calculate [_] _ = 0
calculate [] _  = 0
calculate (x:y:rem) whole 
    | searchrow == [-1] = calculate ([x]++rem) whole  
    | elem x searchrow && elem y searchrow = 1 + calculate ([x]++rem) whole  
    | otherwise = calculate ([x]++rem) whole  
    where  
        a = y - x
        searchrow = if ( a   > ((length whole )-1 ))
        then [-1]
        else   whole !! a
        
calculate (x:y:rem) whole 
    | searchrow == [-1] = calculate ([x]++rem) whole  
    | elem x searchrow && elem y searchrow = 1 + calculate ([x]++rem) whole  
    | otherwise = calculate ([x]++rem) whole  
    where  
        a = y - x
        searchrow = if ( a   > ((length whole )-1 ))
        then [-1]
        else   whole !! a
        
        
        -- wachstum nach unten cone shaped == lösung
        -- ..#..
        -- .#.#.
        -- #...#
        -- .#.#.
        -- ..#..
        
        