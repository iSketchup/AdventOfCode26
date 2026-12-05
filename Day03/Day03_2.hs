module Day03.Day03_2 where
import Data.List (elemIndices)
import Foreign (allocaArray0)

positions :: [String] -> [(Int, Int)]
positions lines = [ (x, y) | (line, y) <- zip lines [0..], x <- elemIndices '#' line ]

process :: [String] -> Int
process lines = (sum (map (checker idxs) idxs)) `div` 4  
    where
        idxs = positions lines
        
checker :: [(Int,Int)] -> (Int,Int) -> Int
checker idxs main = sum ( map (isTsARect idxs) rects)    
    where
        rects = [ getRect main other | other <- idxs, other /= main ]

getRect :: (Int,Int) -> (Int,Int) -> [(Int,Int)]
getRect (ax,ay) (bx,by) = [(ax,ay), (bx,by), (bx-dy, by+dx), (ax-dy, ay+dx)]
    where
        dx = bx - ax
        dy = by - ay
        
isTsARect :: [(Int,Int)] -> [(Int,Int)] -> Int
isTsARect idxs rect = if all (`elem` idxs) rect
                      then 1
                      else 0