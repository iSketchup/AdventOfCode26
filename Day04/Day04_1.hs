module Day04.Day04_1 where
import qualified Data.Set as Set
import Control.Monad (replicateM)
import Data.List (find)


process :: [String] -> Int
process lines = sum (map (length) [ out | tmp <- lines,
                        Just out <- [find (fits tmp) (["?"]++(genCombos tmp))] 
                        ]
                        )
        
genCombos :: String -> [String]
genCombos line = let uniq = Set.toList ( Set.fromList (filter (/= '?') line)) in 
     [w | n <- [1..(length line)], w <- replicateM n uniq]


fits :: String -> String -> Bool
fits line tester =  and ([a == b | (a, b) <- zip line (cycle tester), a /= '?'])

    -- line s a beaut, dosnt work :(     = take (length line) (cycle tester) == line 
                        