{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module SplitPartialFree where
import GHC.Exts

{-# NOINLINE mk #-}
mk :: Int# -> Int# -> Int -> Int
mk k = let f (I# a) b (I# c) = I# (a +# b +# c +# k)
       in f (I# 1#)

{-# NOINLINE p1 #-}
p1 :: Int# -> Int -> Int
p1 = mk 100#

{-# NOINLINE p2 #-}
p2 :: Int -> Int
p2 = p1 2#

{-# NOINLINE result #-}
result :: Int
result = case p2 (I# 4#) of
  I# a -> I# a
