{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module LocalMutual where
import GHC.Exts

{-# NOINLINE result #-}
result :: Int
result =
  let even :: Int -> Int
      even (I# n) = case n ==# 0# of
        1# -> I# 1#
        _  -> odd (I# (n -# 1#))
      odd :: Int -> Int
      odd (I# n) = case n ==# 0# of
        1# -> I# 0#
        _  -> even (I# (n -# 1#))
  in even (I# 101#)
