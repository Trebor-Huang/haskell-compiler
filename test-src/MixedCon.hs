{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module MixedCon where
import GHC.Exts

data T = T Int Int# Bool

{-# NOINLINE mkT #-}
mkT :: Int -> Int# -> Bool -> T
mkT = T

{-# NOINLINE unT #-}
unT :: T -> Int
unT (T (I# a) b True)  = I# (a +# b)
unT (T (I# a) b False) = I# (a -# b)

{-# NOINLINE result #-}
result :: Int
result = case unT (mkT (I# 10#) 7# True) of
  I# a -> case unT (mkT (I# 10#) 7# False) of
    I# b -> I# (a +# b)
