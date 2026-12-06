{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module Foo where
import GHC.Exts

{-# NOINLINE fibs #-}
fibs :: [Int]
fibs = 0 : 1 : zadd fibs (tail fibs)
  where
    zadd (I# x:xs) (I# y:ys) = I# (x +# y) : zadd xs ys
    tail (x:xs) = xs

{-# NOINLINE get #-}
get :: [Int] -> Int -> Int
get (x:xs) 0 = x
get (x:xs) (I# n) = get xs (I# (n -# 1#))

{-# NOINLINE result #-}
result :: Int
result = get fibs 10
