{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module Strict where
import GHC.Exts

data S = S !Int !Int
data U = U {-# UNPACK #-} !Int !Bool

{-# NOINLINE mkS #-}
mkS :: Int -> Int -> S
mkS = S

{-# NOINLINE unS #-}
unS :: S -> Int
unS (S (I# a) (I# b)) = I# (a +# b)

{-# NOINLINE mkU #-}
mkU :: Int -> Bool -> U
mkU = U

{-# NOINLINE unU #-}
unU :: U -> Int
unU (U (I# a) True)  = I# (a +# 1#)
unU (U (I# a) False) = I# (a +# 2#)

{-# NOINLINE result #-}
result :: Int
result =
  case unS (mkS (I# 3#) (I# 4#)) of
    I# a ->
      case unU (mkU (I# 10#) True) of
        I# b ->
          case unU (mkU (I# 10#) False) of
            I# c -> I# (a +# b +# c)
