{-# LANGUAGE CPP #-}

module CppUnsupported where

#ifdef USE_LEFT
bad_value :: Int
bad_value = 1
#else
goodValue :: Int
goodValue = 2
#endif
