{-# LANGUAGE TypeFamilies #-}

module TypeFamiliesFixture where

type family BAD_FAMILY a

class BAD_CLASS a where
  type BAD_ASSOC a
  goodMethod :: a -> a
