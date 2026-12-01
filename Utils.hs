module Utils where

inputReaderToIntList :: String -> IO [Int]
inputReaderToIntList name = do
    content <- readFile name
    return (map read (lines content))