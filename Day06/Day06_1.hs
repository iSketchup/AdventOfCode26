module Day06.Day06_1 where
import qualified Utils (split)
import Debug.Trace (trace)
import qualified Data.IntMap as Set
import qualified Data.Map.Strict as Map
import Data.ByteString (find)
import Control.Monad.State

data Node = Corner Int Int Int Int
             | Wall Int Int Int Int
             | Fill Int Int Int Int
          deriving (Show, Read, Eq, Ord)
          
          
type Stack a = [a]

push :: a -> Stack a -> Stack a
push x s = x : s

pop :: Stack a -> Maybe (a, Stack a)
pop []     = Nothing
pop (x:xs) = Just (x, xs)

process :: [String] -> Int
process inp =  buildHelper net
    where 
     ids = map (\x  ->  (read (x!!0),map read $ Utils.split (x!!1) ',')) $ map (`Utils.split` '-') inp 
     net = map (findCons ids) (map fst ids)
     

findCons :: [(Int, [Int])] -> Int -> (Int, [Int])
findCons whole s =(s, [x | y  <- whole, x  <- if (fst y) == s then snd y else [fst y], (fst y) == s || elem s (snd y)])
     

buildHelper :: [(Int, [Int])] -> Int
buildHelper net = map (\x ->  x) (pop st)
    where 
        corner  = find (2 == length $ snd ) net
        st = do
         map push (map (find ( fst net == ) ) (snd corner))
        


build :: [(Int, [Int])] -> [Int] -> [Int]
build net cur
    | 
    |
    | otherwise = goo,

getdr ::  Int -> [Int] -> [Int]  -> Int
getdr top corner1 corner2 = [x | y <- corner2,  x <- corner1, x == y, x /= top ] !! 0 