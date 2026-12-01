processInput :: [Int] -> [Int]
processInput numbers = 
    let found = processPerLine numbers []
    in
        let foundoccs = map (count numbers) found 
        in
            getMax3idx foundoccs
            
            
            
getMax3idx :: [Int] -> [Int]
getMax3idx list = 
    max list


count :: [Int] -> Int -> Int
count list search = length(filter (\x -> x == search) list)

    
    

processPerLine:: [Int] -> [Int] -> [Int]
processPerLine [] found = found
processPerLine (x:xs) found = 
    if elem x found
    then processPerLine xs found
    else 
        processPerLine xs (found ++ [x])
        
        


main :: IO ()
main = do
    content <- readFile "Day01/inputs.txt"
    let numbers = map read (lines content) :: [Int]

    print (processInput numbers)