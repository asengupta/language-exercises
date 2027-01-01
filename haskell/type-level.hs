{-# LANGUAGE DataKinds, GADTs, KindSignatures, TypeOperators, TypeFamilies, UndecidableInstances #-}
import GHC.TypeLits (Nat, Symbol, type (<=), type (+))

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

c = prepend 10 (EmptyBox::VecBox 'VecNil)

