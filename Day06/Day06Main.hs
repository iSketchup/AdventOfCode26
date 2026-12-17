import qualified Utils
import qualified Day06.Day06_1


main :: IO ()
main = do
    input <- Utils.inputReaderToStringList "Day06/inputs"
    print input
    print (Day06.Day06_1.process input)
    print (Day06.Day06_1.process input)