module Day03.Day03_2Scrap where
import Data.List (elemIndices)

process :: [String] -> Int
process lines = perLine (linemaker lines)
        
linemaker :: [String]  ->[[Int]]
linemaker lines =  map (elemIndices '#') lines 
  
perLine :: [[Int]]  -> Int
perLine whole@(x:rem) = (helper whole)  + (perLine rem )
perLine [] = 0

helper :: [[Int]]   -> Int
helper ([]:_) = 0
helper whole@((x:[]):wholerem)= calculate x ([] ++ wholerem) 0
helper whole@((x:linerem):wholerem)= (calculate x ([linerem] ++ wholerem) 0)  + (helper ([linerem] ++ wholerem))

calculate :: Int  -> [[Int]] -> Int  -> Int  
calculate _ [] _ = 0
calculate _ [[]] _= 0
calculate s ([]:rem) r = calculate s rem (r+1)
calculate searcher whole@((x:[]):rem) row= trueCalc x (rem) row + calculate searcher rem (row+1)
calculate searcher whole@((x:xs):rem) row= trueCalc x ([xs] ++ rem) row + calculate searcher ([xs] ++ rem) row

trueCalc :: Int -> [[Int]] -> Int ->  Int 
trueCalc _ [] _ = 0
trueCalc s ([]:rem) r = trueCalc s rem (r+1)

trueCalc search whole@((x:xs):rem) row 
    | any (\x -> snd x > (length whole)-1 || snd x < 0) [vectorL, vectorR, vectorD] || 
      any (\x -> fst x > (length (whole!!0))-1 || fst x < 0) [vectorL, vectorR, vectorD] 
      = trueCalc search ([xs]++rem) (row)
      
    | elem (fst vectorL) (whole !! (snd vectorL)) &&
      elem (fst vectorR) (whole !! (snd vectorR)) && 
      elem (fst vectorD) (whole !! (snd vectorD)) = 1 + trueCalc search ([xs]++rem) (row)
    | otherwise = 0
    where 
        s = (search,0) 
        vectorL = vectorAdd s (x, row)
        vectorR = vectorAdd s ((search + x), (search - x))
        vectorD = vectorAdd s (vectorAdd vectorL vectorR)
        
vectorAdd :: (Int,Int) -> (Int,Int)  -> (Int,Int)
vectorAdd a b = (((fst a)+(fst b)),((snd a)+(snd b)))

vectorSub :: (Int,Int) -> (Int,Int)  -> (Int,Int)
vectorSub a b = (((fst a)-(fst b)),((snd a)-(snd b)))