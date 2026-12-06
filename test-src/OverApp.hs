{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module OverApp where
import GHC.Exts

{-# NOINLINE add #-}
add :: Int -> Int -> Int
add (I# a) (I# b) = I# (a +# b)

{-# NOINLINE idf #-}
idf :: (Int -> Int -> Int) -> (Int -> Int -> Int)
idf f = f

{-# NOINLINE k #-}
k :: Int -> Int -> Int -> Int
k (I# a) (I# b) (I# c) = I# (a +# b +# c)

{-# NOINLINE result #-}
result :: Int
result = case idf add (I# 3#) (I# 4#) of
  I# a -> case k (I# 1#) (I# 2#) (I# 3#) of
    I# b -> I# (a +# b)
