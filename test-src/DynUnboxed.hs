{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module DynUnboxed where
import GHC.Exts

{-# NOINLINE pick #-}
pick :: Bool -> (Int# -> Int#) -> (Int# -> Int#) -> (Int# -> Int#)
pick b f g = if b then f else g

{-# NOINLINE foo #-}
foo :: Bool
foo = False

{-# NOINLINE result #-}
result :: Int
result = I# (pick foo (+# 1#) (-# 1#) 5#)
