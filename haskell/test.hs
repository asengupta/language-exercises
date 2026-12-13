add :: Int -> Int -> Int
add x y = x + y

adds :: (Int, Int) -> Int
adds (x,y) = x + y

main = putStrLn "Hello, world!"
aPair = (3, 5)

sq2 :: Int -> Int
sq2 x = (*) x x

plus::Int -> Int -> Int
plus x y = x + y

fact::Int -> Int
fact 0 = 1
fact n = (*) n (fact (n - 1))

myMap::[Int]->[Int]
myMap []=[]
myMap (x:xs) = (x*2):(myMap xs)

doubleCPS::([Int]->r)->[Int]->r
doubleCPS next [] = (next [])
doubleCPS next (x:xs) = doubleCPS (\remaining -> (next ((x * 2) : remaining))) xs

foldCPS::(Int->Int->Int)->(Int->r)->[Int]->Int->r
foldCPS fold next [] seed = (next seed)
foldCPS fold next (x:xs) seed = foldCPS fold (\remaining -> next (fold x remaining)) xs seed

data Shape = Circle Double | Rectangle Double Double
area::Shape->Double
area (Circle r) = 3.1415927 * r * r
area (Rectangle l b) = l * b

isGreaterThanSeven::Int->String
isGreaterThanSeven n = if n > 7 then "Greater than 7" else "Not greater than 7"

numberBand::Int->String
numberBand n
  | (n < 0) = "Less than zero"
  | (n == 0) = "Equal to zero"
  | otherwise = "Greater than zero"
