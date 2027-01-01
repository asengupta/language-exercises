{-# LANGUAGE DataKinds, GADTs, KindSignatures, TypeOperators #-}
import GHC.TypeLits (Nat, Symbol, type (<=), type (+))

data UnitType where
     Soldier::Nat -> UnitType
     Citizen::Symbol -> UnitType
     Engineer::Symbol -> Nat -> UnitType

data Unit (s::UnitType) where
  MkSoldier::String -> Unit ('Soldier strength)
  MkCitizen::String -> Unit ('Citizen name)
  MkEngineer::String -> Unit ('Engineer engineeringBranch 40)

fight::(10 <= strength) => Unit ('Soldier strength) -> String
fight s = "Fighting"

x = fight (MkSoldier "John"::Unit ('Soldier 1))

train::Unit ('Soldier str) -> Unit ('Soldier (str + 10))
train (MkSoldier name) = MkSoldier name
-- type family TrainUp s (ut::'Soldier str) :: ('Soldier (str + 10)) where
  -- TrainUp ('Soldier str) = 'Soldier (str + 10)

-- y = (TrainUp ('Soldier 20))
