{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module SplitPartial2 where
import GHC.Exts

{-# NOINLINE f #-}
f :: Int -> Int# -> Int -> Int
f (I# a) b (I# c) = I# (a +# b +# c)

{-# NOINLINE p1 #-}
p1 :: Int# -> Int -> Int
p1 = f (I# 1#)

{-# NOINLINE p2 #-}
p2 :: Int -> Int
p2 = p1 2#

{-# NOINLINE result #-}
result :: Int
result = case p2 (I# 3#) of
  I# a -> I# a
