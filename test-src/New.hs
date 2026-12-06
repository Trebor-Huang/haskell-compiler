{-# LANGUAGE NoImplicitPrelude, MagicHash #-}

module New where

import GHC.Exts

newtype P = P {unP :: Int}

{-# NOINLINE foo #-}
foo :: P -> P
foo (P (I# r)) = P (I# (negateInt# r))

{-# NOINLINE result #-}
result :: Int
result = unP (foo (P 3))
