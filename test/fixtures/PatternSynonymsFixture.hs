{-# LANGUAGE PatternSynonyms #-}

module PatternSynonymsFixture where

pattern BAD_VALUE = Nothing

pattern GoodValue = Just ()
