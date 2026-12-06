{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module NestedThunkFun where
import GHC.Exts

{-# NOINLINE add #-}
add :: Int -> Int -> Int
add (I# a) (I# b) = I# (a +# b)

{-# NOINLINE g #-}
g :: Int -> Int -> Int
g = add

{-# NOINLINE f #-}
f :: Int -> Int -> Int
f = g

{-# NOINLINE result #-}
result :: Int
result = f (I# 1#) (I# 2#)
