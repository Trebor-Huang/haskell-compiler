{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module CaseApp where
import GHC.Exts

{-# NOINLINE add #-}
add :: Int -> Int -> Int
add (I# a) (I# b) = I# (a +# b)

{-# NOINLINE result #-}
result :: Int
result =
  case add (I# 10#) (I# 20#) of
    I# a -> case add (I# a) (I# 1#) of
      I# b -> I# b
