{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module Deep where
import GHC.Exts

{-# NOINLINE sumTo #-}
sumTo :: Int -> Int -> Int
sumTo (I# n) (I# acc) =
  case n ==# 0# of
    1# -> I# acc
    _  -> sumTo (I# (n -# 1#)) (I# (acc +# n))

{-# NOINLINE result #-}
result :: Int
result = sumTo (I# 100000#) (I# 0#)
