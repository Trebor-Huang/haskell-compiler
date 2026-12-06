{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module CaseFun where
import GHC.Exts

{-# NOINLINE foo #-}
foo :: Int -> Int
foo x = x

{-# NOINLINE result #-}
result :: Int
result = case foo of
  r -> r 1
