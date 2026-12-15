import qualified Utils
import qualified Day05.Day05_1
import qualified Day05.Day05_2

main :: IO ()
main = do
    input <- Utils.inputReaderToStringList "Day05/inputs"
    print input
    print (Day05.Day05_1.process (input !! 0))
    print (Day05.Day05_2.process (input !! 0))