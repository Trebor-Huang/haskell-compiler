{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module PartialCon where
import GHC.Exts

data T = T Int Int Int

{-# NOINLINE add3 #-}
add3 (I# a) (I# b) (I# c) = I# (a +# b +# c)

{-# NOINLINE mkT #-}
mkT :: Int -> Int -> Int -> T
mkT = T

{-# NOINLINE t #-}
t :: T
t = mkT (I# 10#) (I# 20#) (I# 30#)

{-# NOINLINE p #-}
p :: Int -> Int -> Int
p = add3 (I# 1#)

{-# NOINLINE q #-}
q :: Int -> Int
q = p (I# 2#)

{-# NOINLINE result #-}
result :: Int
result =
  case t of
    T (I# a) (I# b) (I# c) ->
      case q (I# 3#) of
        I# d -> I# (a +# b +# c +# d)
