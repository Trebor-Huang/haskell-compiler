{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module PrimPartial where
import GHC.Exts

-- Primitive operations are first-class enough to be partially applied.
{-# NOINLINE addP #-}
addP :: Int# -> Int# -> Int#
addP = (+#)

{-# NOINLINE addTwo #-}
addTwo :: Int# -> Int#
addTwo = addP 2#

{-# NOINLINE quotP #-}
quotP :: Int# -> Int# -> Int#
quotP = quotInt#

{-# NOINLINE quotTen #-}
quotTen :: Int# -> Int#
quotTen = quotP 100#

{-# NOINLINE result #-}
result :: Int
result = I# (addTwo 5# +# quotTen 7#)
