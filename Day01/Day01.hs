processPerLine:: [Int] -> [Int] -> [Int]
processPerLine [] found = found
processPerLine (x:xs) found = 
    if elem x found
    then processPerLine xs found
    else 
        processPerLine xs (found ++ [x])
        

processInput :: [Int] -> Int
processInput numbers = 
    let found = processPerLine numbers [] in
        let foundoccs = map (count numbers) found in            
        let couples = zip found foundoccs in
        foldl (*) 1 ( (getTop3 couples [(1,1000),(1,1000),(1,1000)]))
        
        
-- Touple (number, occurances )
getTop3 :: [(Int,Int)] -> [(Int,Int)] -> [Int]
getTop3 (x:xs) three = getTop3 xs (getin x three)
getTop3 [] three = map fst three

getin :: (Int,Int) -> [(Int,Int)] -> [(Int,Int)]
getin looknum three 
    | (snd (three !! 0)) > (snd looknum) = getin (three !! 0) [looknum, (three !! 1), (three !! 2)]
    | (snd (three !! 1)) > (snd looknum) = getin (three !! 1) [(three !! 0), looknum, (three !! 2)]
    | (snd (three !! 2)) > (snd looknum) = [(three !! 0), (three !! 1), looknum]
    | otherwise = three


count :: [Int] -> Int -> Int
count list search = length(filter (\x -> x == search) list)

    
    


        


main :: IO ()
main = do
    content <- readFile "Day01/input.txt"
    let numbers = map read (lines content) :: [Int]

    print (processInput numbers)