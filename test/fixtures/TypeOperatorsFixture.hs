{-# LANGUAGE TypeOperators #-}

module TypeOperatorsFixture where

data a :+: b = Pair a b

type (+++) a b = a :+: b

(+++) :: a -> b -> a :+: b
a +++ b = Pair a b
