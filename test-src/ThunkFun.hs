{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module ThunkFun where
import GHC.Exts

{-# NOINLINE add #-}
add :: Int -> Int -> Int
add (I# a) (I# b) = I# (a +# b)

{-# NOINLINE addT #-}
addT :: Int -> Int -> Int
addT = add

{-# NOINLINE result #-}
result :: Int
result = addT (I# 20#) (I# 22#)
