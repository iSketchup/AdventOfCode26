module Day02.Day02_2 where

process :: [String] -> Int
process inp = 
    let instructions = inp !! 0 in
    let waypoints = "roygbv" in 
    looper instructions waypoints 0

looper :: String -> String -> Int -> Int
looper [] x base = base 
looper (instruction:rem) waypoints base = 
    let temp = (countDistance instruction base waypoints True) in
        looper rem (snd temp) (fst temp) 


countDistance :: Char ->  Int -> String ->  Bool ->  (Int, String)
countDistance search base (cur:rem) firstrun 
    | cur == search && not firstrun = ((base), ([cur]++rem)) -- das könnte gppnen
countDistance search base (cur:rem) firstrun = countDistance search (base+1) (rem++[cur]) False