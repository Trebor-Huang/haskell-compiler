{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module ManyCons where
import GHC.Exts

data T = A | B | C Int | D Int Int | E Bool

{-# NOINLINE tag #-}
tag :: T -> Int
tag t = case t of
  A -> I# 1#
  B -> I# 2#
  C (I# x) -> I# (x +# 10#)
  D (I# x) (I# y) -> I# (x +# y +# 100#)
  E b -> case b of
    True  -> I# 1000#
    False -> I# 2000#

{-# NOINLINE result #-}
result :: Int
result =
  case tag A of
    I# a ->
      case tag B of
        I# b ->
          case tag (C (I# 3#)) of
            I# c ->
              case tag (D (I# 4#) (I# 5#)) of
                I# d ->
                  case tag (E True) of
                    I# e ->
                      case tag (E False) of
                        I# f -> I# (a +# b +# c +# d +# e +# f)
