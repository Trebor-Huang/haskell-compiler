{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module JoinUnit where
import GHC.Exts

{-# NOINLINE f #-}
f :: Int# -> Int
f 0# = I# 10#
f _  = I# 20#

{-# NOINLINE g #-}
g :: [Int] -> Int
g (I# 0# : []) = I# 1#
g (I# 0# : _)  = I# 2#
g _            = I# 3#

{-# NOINLINE ones #-}
ones :: [Int]
ones = I# 0# : ones

{-# NOINLINE result #-}
result :: Int
result =
  case f 0# of
    I# a ->
      case f 5# of
        I# b ->
          case g (I# 0# : []) of
            I# c ->
              case g ones of
                I# d ->
                  case g [] of
                    I# e -> I# (a +# b +# c +# d +# e)
