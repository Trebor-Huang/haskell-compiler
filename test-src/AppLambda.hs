{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module AppLambda where
import GHC.Exts

-- Applications whose head is not a variable exercise rcoNonVarApp.
{-# NOINLINE applyLam #-}
applyLam :: Int# -> Int#
applyLam n = (\x -> x +# 1#) n

{-# NOINLINE applyLam2 #-}
applyLam2 :: Int# -> Int#
applyLam2 n = (\x -> x +# n) 5#

{-# NOINLINE applyLam3 #-}
applyLam3 :: Int# -> Int#
applyLam3 n = (\x y -> x *# y) n 3#

{-# NOINLINE result #-}
result :: Int
result = I# (applyLam 4# +# applyLam2 10# +# applyLam3 6#)
