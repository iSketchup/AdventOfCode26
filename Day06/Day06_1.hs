module Day06.Day06_1 where
import qualified Utils (split)
import Debug.Trace (trace)
import qualified Data.IntMap as Set
import qualified Data.Map.Strict as Map

data Node = Corner Int Int Int Int
             | Wall Int Int Int Int
             | Fill Int Int Int Int
          deriving (Show, Read, Eq, Ord)
          
process :: [String] -> [Int]
process inp = net
    where 
     ids = map (\x  ->  (read (x!!0),map read $ Utils.split (x!!1) ',')) $ map (`Utils.split` '-') inp 
     
     net = findCons ids 7
     
findCons :: [(Int, [Int])] -> Int -> [Int]
findCons whole s = trace (show s) [x | y  <- whole, (fst y) == s || elem s (snd y), x  <- snd y ] 
     
