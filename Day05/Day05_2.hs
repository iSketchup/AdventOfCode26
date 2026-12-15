module Day05.Day05_2 where
import Data.List (elemIndices)
import Control.Monad (replicateM)
import Data.Text (replace)
import GHC.Internal.Numeric (showOct)
import Debug.Trace (trace)
import qualified Data.Set as Set
import Distribution.Simple.Utils (xargs)

process :: String ->  Int
process inp = sum $ Set.toList (loop ops $ Set.fromList [0])

    where 
        ops = (split inp ' ')
        
loop :: [String] ->  Set.Set Int -> Set.Set Int
loop ops found 
    | all (`Set.member` found) candidates = found
    | otherwise =  loop ops (Set.union found (Set.fromList candidates))
    where   
        candidates =  concat $ map (runCombo ops) $ Set.toList found


runCombo ::  [String] -> Int ->  [Int]
runCombo [] num  = [num] 
runCombo (x:xs) cur  =  [purge (match x cur) cur] ++ (runCombo xs cur)

purge :: Int -> Int ->  Int
purge x y 
    | length (show x) > 4 = y
    | otherwise = x

match :: String -> Int -> Int
match ['[',a,']'] base
    | base == 0 = read [a]
    | otherwise = read ((show base) ++ [a])
match ['[','*',a,']'] base = base * (read [a])
match ['[','/',a,']'] base = base `div` (read [a])
match ['[',a,'-','>',b,']'] base = read (map (\n -> if n == a then b else n) (show base))
match ['[','o','c','t',']'] base = read (showOct base "")
match ['[','b','k','s','p',']'] base 
    | length sbase == 1 = 0
    | otherwise = read (take len sbase)
    where 
        sbase = show base
        len = length sbase -1
        
match a base = trace ("unbekannt: " ++ show a ++ " (base = " ++ show base) base

split :: String -> Char -> [String]
split inp c = case break (== c) inp of
    (w, [])     -> [w]
    (w, _:rest) -> w : split rest c
    
-- alles für 0 runnen dann alles auf die liste der ergebnisse runnen usw wenn nichts neues dann fertig