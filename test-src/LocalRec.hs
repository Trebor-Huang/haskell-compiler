{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module LocalRec where
import GHC.Exts

{-# NOINLINE result #-}
result :: Int
result =
  let go :: Int -> Int -> Int
      go (I# n) (I# acc) =
        case n ==# 0# of
          1# -> I# acc
          _  -> go (I# (n -# 1#)) (I# (acc +# n))
  in go (I# 1000#) (I# 0#)
