{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module SplitArgs where
import GHC.Exts

-- Interleaved pointer and non-pointer arguments exercise the two stacks.
{-# NOINLINE f #-}
f :: Int -> Int# -> Int -> Int# -> Int
f (I# a) b (I# c) d = I# (a +# b +# c +# d)

{-# NOINLINE g #-}
g :: Int -> Int# -> Int
g (I# a) b = I# (a +# b)

{-# NOINLINE g1 #-}
g1 :: Int# -> Int
g1 = g (I# 10#)

{-# NOINLINE k #-}
k :: Int# -> Int -> Int
k a (I# b) = I# (a +# b)

{-# NOINLINE k1 #-}
k1 :: Int -> Int
k1 = k 4#

{-# NOINLINE h #-}
h :: Int# -> Int -> Int# -> Int
h a (I# b) c = I# (a +# b +# c)

{-# NOINLINE result #-}
result :: Int
result =
  case f (I# 1#) 2# (I# 3#) 4# of
    I# a ->
      case g1 5# of
        I# b ->
          case h 6# (I# 7#) 8# of
            I# c ->
              case k1 (I# 5#) of
                I# d -> I# (a +# b +# c +# d)
