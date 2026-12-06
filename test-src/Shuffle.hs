{-# LANGUAGE NoImplicitPrelude, MagicHash #-}

module Shuffle where

import GHC.Exts

{-# NOINLINE flip #-}
flip :: (a -> b -> c) -> (b -> a -> c)
flip f x y = f y x

{-# NOINLINE subtr #-}
subtr :: Int -> Int -> Int
subtr (I# i) (I# j) = I# (i -# j)

{-# NOINLINE result #-}
result :: Int
result = flip subtr 5 3  -- (-2)
