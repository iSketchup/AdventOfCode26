import qualified Utils 
import qualified Day04.Day04_1
import qualified Day04.Day04_2

main :: IO ()
main = do

    input <- Utils.inputReaderToStringList "Day04/input"
    print (Day04.Day04_1.process input )
    print (Day04.Day04_2.process input )
