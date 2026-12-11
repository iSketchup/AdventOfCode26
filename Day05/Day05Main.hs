import qualified Utils
import qualified Day05.Day05_1

main :: IO ()
main = do
    input <- Utils.inputReaderToStringList "Day05/input"
    print input
    print (Day05.Day05_1.process (input !! 0))