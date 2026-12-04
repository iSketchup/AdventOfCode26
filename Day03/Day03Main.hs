module Day03.Day03Main where

import qualified Utils
import qualified Day03.Day03_1
import qualified Day03.Day03_2


main :: IO ()
main = do
    input <- Utils.inputReaderToStringList "Day03/inputs.txt"
    print input
    print (Day03.Day03_1.process input)
    print (Day03.Day03_2.process input)
