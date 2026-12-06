{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module Mutual where
import GHC.Exts

{-# NOINLINE isEven #-}
isEven :: Int -> Int
isEven (I# n) = case n ==# 0# of
  1# -> I# 1#
  _  -> isOdd (I# (n -# 1#))

{-# NOINLINE isOdd #-}
isOdd :: Int -> Int
isOdd (I# n) = case n ==# 0# of
  1# -> I# 0#
  _  -> isEven (I# (n -# 1#))

{-# NOINLINE result #-}
result :: Int
result = isEven (I# 100#)
