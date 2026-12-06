{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module A where
import GHC.Exts

{-# NOINLINE id #-}
id :: Int# -> Int#
id x = x

result :: Int
result = I# (id 1#)
