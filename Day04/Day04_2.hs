module Day04.Day04_2 where
import Data.List (findIndices)
import qualified Data.Set as Set
import Control.Monad (replicateM)
import Data.List (find)
import Data.Maybe (fromMaybe)


process :: [String] -> Int
process lines = findSolLength (concat lines)

findSolLength :: String -> Int
findSolLength s = head [n | n <- [1 .. length s], valid s n]

valid :: String -> Int -> Bool
valid s n = all ok [0 .. n - 1]
  where
    ok r = allSame (filter (/= '?') (every n (drop r s)))

every :: Int -> [a] -> [a]
every _ [] = []
every n xs@(x:_) = x : every n (drop n xs)

allSame :: Eq a => [a] -> Bool
allSame []     = True
allSame (x:xs) = all (== x) xs