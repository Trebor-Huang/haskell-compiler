{-# LANGUAGE NoImplicitPrelude, MagicHash #-}

module Partial where

import GHC.Exts

data Pair a b = P a b

{-# NOINLINE mkPair #-}
mkPair :: Int -> Int -> Pair Int Int
mkPair = P

{-# NOINLINE pair5 #-}
pair5 :: Int -> Pair Int Int
pair5 = P (I# 5#)

{-# NOINLINE apply #-}
apply :: (a -> b) -> a -> b
apply f x = f x

{-# NOINLINE twice #-}
twice :: (a -> a) -> a -> a
twice f x = f (f x)

{-# NOINLINE add1 #-}
add1 :: Int -> Int
add1 (I# x) = I# (x +# 1#)

{-# NOINLINE both #-}
both :: Pair Int Int -> Int
both (P (I# a) (I# b)) = I# (a +# b)

-- (5 + 7) + (twice add1 0) + (apply add1 0) = 12 + 2 + 1 = 15
{-# NOINLINE result #-}
result :: Int
result =
  case both (pair5 (I# 7#)) of
    I# n ->
      case twice add1 (I# 0#) of
        I# m ->
          case apply add1 (I# 0#) of
            I# k -> I# (n +# m +# k)
