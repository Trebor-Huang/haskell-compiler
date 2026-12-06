{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module Simple where
import GHC.Exts

{-# NOINLINE double #-}
double :: [Int] -> [Int]
double (I# x:xs) = I# (x +# x) : double xs

{-# NOINLINE powers #-}
powers :: [Int]
powers = 1 : double powers

{-# NOINLINE foo #-}
foo :: [Int] -> Int
foo (_:x:xs) = x
foo _ = 10

{-# NOINLINE result #-}
result :: Int
result = foo powers
