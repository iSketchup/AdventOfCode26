module Day05.Day05_2 where
import Data.List (elemIndices)
import Control.Monad (replicateM)
import Data.Text (replace)
import GHC.Internal.Numeric (showOct)
import Debug.Trace (trace)
import qualified Data.Set as Set

process :: String -> Int
process inp = sum( Set.fromList (map (runCombo 0) (genCombos 3 3 (split inp ' '))))



runCombo ::  Int -> [String]-> Int
runCombo num [] = num 
runCombo cur (x:xs) = runCombo (match x cur) xs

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

genCombos :: Int -> Int -> [String] -> [[String]]
genCombos start stop inp =
        [w | n <- [start .. stop], w <- replicateM n inp]
     
split :: String -> Char -> [String]
split inp c = case break (== c) inp of
    (w, [])     -> [w]
    (w, _:rest) -> w : split rest c