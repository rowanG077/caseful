{-# LANGUAGE TemplateHaskell #-}

module TemplateHaskellFixture where

$(pure [])

quotedValue :: Int
quotedValue = $(pure [|1|])
