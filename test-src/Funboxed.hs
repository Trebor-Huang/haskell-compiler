{-# LANGUAGE NoImplicitPrelude, MagicHash #-}

module Funboxed where

import GHC.Exts

{-# NOINLINE foo #-}
foo :: Int# -> Int#
foo r = r +# 2#

{-# NOINLINE result #-}
result :: Int
result = I# (foo 5#)
