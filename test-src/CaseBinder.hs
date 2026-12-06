{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module CaseBinder where
import GHC.Exts

data T = A Int | B

{-# NOINLINE f #-}
f :: T -> T
f x = case x of
  A n -> x
  B   -> x

{-# NOINLINE result #-}
result :: Int
result = case f (A (I# 7#)) of
  A (I# n) -> I# n
  B        -> I# 99#
