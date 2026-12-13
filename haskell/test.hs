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

