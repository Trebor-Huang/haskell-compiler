{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module Edge where
import GHC.Exts

data T = A Int | B

{-# NOINLINE f #-}
f :: T -> Int
f t = case t of
  x@(A (I# n)) -> case x of
    A (I# m) -> I# (n +# m)
  B -> I# 99#

{-# NOINLINE big #-}
big :: Int# -> Int
big x = case x of
  10000000000# -> I# 1#
  -3#          -> I# 2#
  _            -> I# 0#

{-# NOINLINE add #-}
add :: Int -> Int -> Int
add (I# a) (I# b) = I# (a +# b)

{-# NOINLINE apply #-}
apply :: (a -> b) -> a -> b
apply g x = g x

{-# NOINLINE quotRem #-}
quotRem :: Int -> Int -> Int
quotRem (I# a) (I# b) = I# (quotInt# a b +# remInt# a b)

{-# NOINLINE result #-}
result :: Int
result =
  case f (A (I# 7#)) of
    I# a ->
      case big 10000000000# of
        I# b ->
          case big (-3#) of
            I# c ->
              case apply add (I# 3#) (I# 4#) of
                I# d ->
                  case quotRem (I# (-7#)) (I# 3#) of
                    I# e -> I# (a +# b +# c +# d +# e)
