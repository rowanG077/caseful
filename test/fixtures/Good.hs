module GoodModule where

data UuidValue stateVar = HttpValue
  { recordField :: stateVar
  }

goodValue :: UuidValue stateVar -> stateVar
goodValue HttpValue{recordField = fieldValue} = fieldValue

withLambda :: [Int] -> [Int]
withLambda values = map (\stateVar -> stateVar + 1) values
