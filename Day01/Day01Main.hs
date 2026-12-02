import qualified Utils
import qualified Day01.Day01_1
import qualified Day01.Day01_2

main :: IO ()
main = do
    input <- Utils.inputReaderToIntList "Day01/input.txt"
    print (Day01.Day01_1.processPart1 input)
    print (Day01.Day01_2.processPart2 input)