{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module LocalCycle where
import GHC.Exts

{-# NOINLINE get #-}
get :: [Int] -> Int -> Int
get (x:xs) 0 = x
get (x:xs) (I# n) = get xs (I# (n -# 1#))

{-# NOINLINE result #-}
result :: Int
result =
  let ones :: [Int]
      ones = I# 1# : ones
  in get ones 10
