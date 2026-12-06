{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module ManyArgs where
import GHC.Exts

{-# NOINLINE f #-}
f :: Int -> Int -> Int -> Int -> Int
f (I# a) (I# b) (I# c) (I# d) = I# (a +# b +# c +# d)

{-# NOINLINE g #-}
g :: Int -> Int -> Int
g = f (I# 1#) (I# 2#)

{-# NOINLINE result #-}
result :: Int
result = g (I# 3#) (I# 4#)
