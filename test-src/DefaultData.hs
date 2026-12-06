{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module DefaultData where
import GHC.Exts

data T = A Int | B Int

{-# NOINLINE f #-}
f :: T -> Int
f x = case x of
  A n -> n
  _   -> I# 42#

{-# NOINLINE mkA #-}
mkA :: Int -> T
mkA = A

{-# NOINLINE result #-}
result :: Int
result = case f (mkA (I# 7#)) of
  I# a -> case f (B (I# 5#)) of
    I# b -> I# (a +# b)
