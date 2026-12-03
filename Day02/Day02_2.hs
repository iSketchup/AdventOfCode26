module Day02.Day02_2 where

process :: [String] -> Int
process inp = 
    let instructions = inp !! 0 in
    let waypoints = "roygbv" in 
    looper (sortInst instructions) waypoints 0

looper :: String -> String -> Int -> Int
looper [] x base = base 
looper (instruction:rem) waypoints base = 
    let temp = (countDistance instruction base waypoints True) in
        looper rem (snd temp) (fst temp) 


sortInst :: String ->  String
sortInst x = filter (=='r') x ++ filter (=='v') x ++ filter (=='b') x  ++ filter (=='g') x ++ filter (=='y') x ++ filter (=='o') x 

getBest  :: String -> Char ->  String
getBest (x:rem) start
    | x == start = [x] ++ rem  
getBest (x:rem) start = getBest (rem ++ [x]) start

countDistance :: Char ->  Int -> String ->  Bool ->  (Int, String)
countDistance search base (cur:rem) firstrun 
    | cur == search && not firstrun = ((base), ([cur]++rem))
countDistance search base (cur:rem) firstrun = countDistance search (base+1) (rem++[cur]) False