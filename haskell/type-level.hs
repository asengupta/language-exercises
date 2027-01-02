{-# LANGUAGE DataKinds, GADTs, KindSignatures, TypeOperators, TypeFamilies, UndecidableInstances #-}
import GHC.TypeLits (Nat, Symbol, type (<=), type (+))
import Data.Kind (Type)
import Data.Type.Bool (If)
import GHC.TypeLits (type (<=?), KnownNat, natVal)
import GHC.Exts.Stack.Constants (offsetStgAtomicallyFrameResult)

data UnitType where
     Soldier::Nat -> UnitType
     Citizen::Symbol -> UnitType
     Engineer::Symbol -> Nat -> UnitType

data Unit (s::UnitType) where
  MkSoldier::String -> Unit ('Soldier strength)
  MkCitizen::String -> Unit ('Citizen name)
  MkEngineer::String -> Unit ('Engineer engineeringBranch yoe)

fight::(10 <= strength) => Unit ('Soldier strength) -> String
fight s = "Fighting"

x = fight (MkSoldier "John"::Unit ('Soldier 100))
y = fight (MkSoldier "Fred"::Unit ('Soldier 13))

train::Unit ('Soldier str) -> Unit ('Soldier (str + 10))
train (MkSoldier name) = MkSoldier name

type family TrainUp (ut::UnitType) :: UnitType where
  TrainUp ('Soldier str) = 'Soldier (str + 10)
  TrainUp ('Engineer branch yoe) = 'Engineer branch (yoe + 1)
  TrainUp ('Citizen profession) = 'Citizen profession

promote::Unit s -> Unit (TrainUp s)
promote (MkSoldier name) = MkSoldier name
promote (MkEngineer name) = MkEngineer name
promote (MkCitizen name) = MkCitizen name

-- Type is unconstrained in engineeringBranch and yoe until passed into something which fixes the type
z = MkEngineer "Mojo"

data Vec a where
  VecNil::Vec a
  VecCons::a -> Vec a -> Vec a

data VecBox (s::Vec a) where
  VBox::VecBox s
  EmptyBox::VecBox 'VecNil

prepend::a -> VecBox ls -> (VecBox ('VecCons a ls))
prepend x v = VBox
boxy = VBox::(VecBox ('VecCons 50 ('VecCons 60 ('VecCons 70 'VecNil))))

c = prepend (10::Nat) (EmptyBox::VecBox 'VecNil)

type family IsSorted (ls::Vec Nat) :: Bool where
  IsSorted ('VecNil) = 'True
  IsSorted ('VecCons e 'VecNil) = 'True
  IsSorted ('VecCons left ('VecCons right rest)) = (If (left <=? right) (IsSorted ('VecCons right rest)) 'False)

doOnlyWithSorted::IsSorted s ~ 'True => VecBox s -> VecBox s
doOnlyWithSorted x = x

lol = doOnlyWithSorted boxy 

-- class TestTypeClass (t::Nat) where
  -- dbl::Nat -> Nat

data Wrapper (t::Nat) where
  Wr::Wrapper n
    deriving Show

doubleNat::Wrapper n -> Wrapper (n + n)
doubleNat x = Wr

getNat::KnownNat n => Wrapper n -> Integer
getNat x = natVal x
v = Wr::Wrapper (10)
vx = doubleNat v

type family Dbl (x::Nat)::Nat where
  Dbl n = n + n

doubleNat2::Wrapper (s::Nat) -> Wrapper (Dbl s)
doubleNat2 _ = Wr

class SomeTypeClass (s::Nat) where
  dbl::(KnownNat s) => Wrapper s -> Wrapper (s + s)
  random::(KnownNat s) => Wrapper s -> Wrapper (t::Nat)

instance SomeTypeClass (s::Nat) where
  dbl _ = Wr
  -- Returning x as a very specific type, but t is dictated by the caller, so nothing stops the caller
  -- from treating the result as Wrapper ('Nat 1000)
  -- random x = let v = natVal x in
            -- (if v == 10 then x else x)

data MyBoxKind a where
    MyBox::t -> MyBoxKind t

data MyBoxWrapper (s::MyBoxKind n) where
  MBW::MyBoxWrapper ('MyBox t)

ddd = MBW::MyBoxWrapper ('MyBox (10))

