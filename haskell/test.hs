{-# LANGUAGE GADTs, KindSignatures #-}
import Data.Kind (Type)
import GHC.Internal.TypeLits (Nat)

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

newtype MyST s a = ST (s -> [(a, s)])
app (ST fn) state = fn state

instance Functor (MyST s) where
  fmap g (ST fn) = ST (\inp -> case (fn inp) of
                              [] -> []
                              [(v, s')] -> [(g v, s')]
                      )
someST2 = ST (\s -> case s of
                      0 -> []
                      _ -> [(s, s-1)])
dblDec = (\x -> x * 2) <$> someST2

manyST st = alternative (pure (:) <*> st <*> manyST st) (pure [])

instance Applicative (MyST s) where
  pure x = ST (\s -> [(x, s)])
  sf <*> sx = ST(\inp -> case (app sf inp) of
                      [] -> []
                      [(fv, fs)] -> app (fv <$> sx) fs
                      -- [(fv, fs)] -> []
      )

alternative::(MyST s a) -> (MyST s a) -> (MyST s a)
alternative lhs rhs = ST (\inp ->
                              case (app lhs inp) of
                                [] -> app rhs inp
                                res -> res
                         )

data MyOutcome t = MySuccess t | MyFailure String
  deriving Show

data Person = Person String Int deriving Show

type ValidationST t = [String] -> (MyOutcome t, [String])
checkName::String -> ValidationST String
checkName name = \log -> case name of
                          "" -> (MyFailure "name cannot be empty", log ++ ["name cannot be empty"])
                          name -> (MySuccess name, log)

checkAge::Int -> ValidationST Int
checkAge age log
                | age < 18 = (MyFailure "Cannot be less than 18", log ++ ["cannot be less than 18"])
                | otherwise = (MySuccess age, log)
purePerson p = \x -> (MySuccess p, x)

infixl 4 <%>
(<%>)::ValidationST (attrRight -> attrFinal) -> ValidationST attrRight -> ValidationST attrFinal
stp <%> stx = (\log -> let (vp, sp) = stp log
                           (vx, sx) = stx sp in
                                          case (vp, vx) of
                                            (MySuccess f, MySuccess x) -> (MySuccess (f x), sx)
                                            (MyFailure f, MySuccess _) -> (MyFailure f, sx)
                                            (MySuccess _, MyFailure f) -> (MyFailure f, sx)
                                            (MyFailure _, MyFailure f) -> (MyFailure f, sx)
                           )

o = purePerson Person <%> checkName "Mojo" <%> checkAge 10

fmapST g st = \s -> let (stv, sts) = st s
                    in (g stv, sts)

deposit amt = \bal -> (["Deposited"], bal + amt)
f = fmapST (++) (deposit 300)

data MyPoint = MyPoint Int Int deriving Show
distance (MyPoint x1 y1) (MyPoint x2 y2) = (x1 - x2) ^ 2  + (y1 - y2)  ^ 2

dstPairs c = map (\p -> (p, distance c p))
minimumByDistance [] = Nothing
minimumByDistance points = Just (foldl (\(pl, dl) (pr, dr) -> if dl < dr then (pl, dl) else (pr, dr)) (head points) (tail points))

foldlCPS::(b -> a -> b) -> [a] -> (b -> b) -> (b -> b)
foldlCPS f [] core = core
foldlCPS f (x:xs) core = let hole = foldlCPS f xs core in
                                    \acc -> hole (f acc x)

foldlCPS2 f = foldr (\x hole -> \acc -> hole (f acc x))

foldlCPSRefactor::(b -> a -> b) -> [a] -> b -> b
foldlCPSRefactor f [] core = core
foldlCPSRefactor f (x:xs) core = let hole = foldlCPSRefactor f xs core
                                     h = x in
                                        (f hole h)
folderol f = foldlCPSRefactor (\rest current -> \acc -> rest (f acc current))

data Lmao a
  where
    AType::String -> Lmao String
    BType::Int -> String -> Lmao Int

doSomething::Lmao a -> a
doSomething (AType s) = s
doSomething (BType i s) = i

data PaymentLifecycleState where
data Committed
data Uncommitted
data Cancelled
data Authorised
data PendingAuthorisation
data AuthorisationDenied
data Failed
data Refunded
data Succeeded
data AuthorisationSucceeded

class Refundable p
instance Refundable Succeeded
instance Refundable Failed

data PaymentState p
  where
    Initiate::PaymentState Uncommitted
    Commit:: PaymentState Uncommitted -> PaymentState Committed
    Authorise:: PaymentState Committed -> PaymentState PendingAuthorisation
    DeclineAuth:: PaymentState PendingAuthorisation -> PaymentState AuthorisationDenied
    Authorised:: PaymentState PendingAuthorisation -> PaymentState AuthorisationSucceeded
    SucceedPayment:: PaymentState AuthorisationSucceeded -> PaymentState Succeeded
    FailPayment:: PaymentState AuthorisationSucceeded -> PaymentState Failed
    Refund:: Refundable r => PaymentState r -> PaymentState Refunded

path = Authorise . Commit $ Initiate

infixl 9 |>
fLeft |> fRight = fRight . fLeft

path2 = Commit |> Authorise $ Initiate

doubleFirstN::(Ord a, Num a) => a -> [a]
doubleFirstN 0 = []
doubleFirstN n = n : doubleFirstN (n - 1)

data SomeBox a where
  SB::a -> SomeBox a
  EmptyBox::SomeBox a
    deriving Show

instance Functor SomeBox where
  fmap::(a -> b) -> SomeBox a -> SomeBox b
  fmap g (SB x) = SB (g x)
  fmap _ EmptyBox = EmptyBox

instance Applicative SomeBox where
  pure::a -> SomeBox a
  pure x = SB x

  (<*>)::SomeBox (a -> b) -> SomeBox a -> SomeBox b
  (SB f) <*> (SB x) = SB (f x)

class Applicative t => Alternate (t::Type -> Type) where
  empty::t a
  alternate::t a -> t a -> t a

instance Alternate SomeBox where
  empty = EmptyBox
  alternate lhs rhs = case lhs of
                        EmptyBox -> rhs
                        _ -> lhs

manyThings::Alternate m => m a -> m [a]
manyThings thing = alternate (pure (:) <*> thing <*> manyThings thing) (pure [])

manyMaybe::Applicative f => f a -> f [a] 
manyMaybe x = pure (:) <*> x <*> manyMaybe x

