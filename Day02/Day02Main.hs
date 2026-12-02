import qualified Utils
import qualified Day02.Day02_1
import qualified Day02.Day02_2

main :: IO ()
main = do
    input <- Utils.inputReaderToStringList "Day02/input.txt"
    print (Day02.Day02_1.process input)
    print (Day02.Day02_2.process input)
    