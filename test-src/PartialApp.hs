{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module PartialApp where

import GHC.Exts

{-# NOINLINE add #-}
add :: Int -> Int -> Int
add (I# a) (I# b) = I# (a +# b)

{-# NOINLINE add3 #-}
add3 :: Int -> Int
add3 = add 3

{-# NOINLINE appTwice #-}
appTwice :: (Int -> Int) -> Int -> Int
appTwice f x = f (f x)

-- add3 is an updatable partial application; appTwice uses add3 twice
{-# NOINLINE result #-}
result :: Int
result = case appTwice add3 4 of
  I# n -> I# (n +# 1#)
