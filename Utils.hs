module Utils where

inputReaderToIntList :: String -> IO [Int]
inputReaderToIntList name = do
    content <- readFile name
    return (map read (lines content))
    
inputReaderToStringList :: String -> IO [String]
inputReaderToStringList name = do
    content <- readFile name
    return (lines content)

     
split :: String -> Char -> [String]
split inp c = case break (== c) inp of
    (w, [])     -> [w]
    (w, _:rest) -> w : split rest c
    