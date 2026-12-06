{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module LitCase where
import GHC.Exts

{-# NOINLINE f #-}
f :: Int# -> Int
f x = case x of
  0# -> I# 100#
  1# -> I# 200#
  _  -> I# (x +# 1000#)

{-# NOINLINE result #-}
result :: Int
result = case f 1# of
  I# a -> case f 7# of
    I# b -> I# (a +# b)
