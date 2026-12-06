double :: Int -> Int
double a = 2*a 

isEven :: Int -> Bool 
isEven a = 
    let x = a `mod` 2 
    in
        if x > 0 
        then False
        else True
        
myMax :: Int -> Int -> Int
myMax a b = if a > b then a else b
    
sign :: Int -> String
sign 0 =  "Zero"
sign x
    | x > 0 =  "Pos"
    | x < 0 =  "Neg"
    | otherwise =  "na"

mNot :: Bool -> Bool
mNot True = False
mNot False = True

foid :: [Int] -> Int -> Int
foid [] b = b
foid (x:xs) b = x

myLength :: [Int] -> Int
myLength x = length x

mSum :: [Int] -> Int
mSum (x:xs) = x + sum xs
mSum [] = 0

contains :: Int -> [Int] -> Bool
contains s [] = False
contains s (x:xs) 
    | s == x = True
    | otherwise = contains s xs
    
dividents :: Int -> Int -> [Int]
dividents a b = [x | x <- [1..(min a b)], a `mod` x == 0, b `mod` x == 0]



main :: IO ()
main = do
    print(double 5)
    print(isEven 20)
    print(myMax 67 12)
    print(sign (010))
    print(mNot False)
    print(foid [] 0 )
    print(mSum [10, 20, 30] )
    print(contains 5 [1, 2, 0, 8])
    print(foldl (+) 0 [10, 20, 30])
    
    print(dividents 12 18)