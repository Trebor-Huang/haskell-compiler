{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module Overflow where
import GHC.Exts

{-# NOINLINE minI #-}
minI :: Int
minI = I# (-9223372036854775808#)

{-# NOINLINE maxI #-}
maxI :: Int
maxI = I# 9223372036854775807#

{-# NOINLINE addO #-}
addO :: Int -> Int -> Int
addO (I# a) (I# b) = I# (a +# b)

{-# NOINLINE subO #-}
subO :: Int -> Int -> Int
subO (I# a) (I# b) = I# (a -# b)

{-# NOINLINE mulO #-}
mulO :: Int -> Int -> Int
mulO (I# a) (I# b) = I# (a *# b)

{-# NOINLINE negO #-}
negO :: Int -> Int
negO (I# a) = I# (negateInt# a)

{-# NOINLINE quotO #-}
quotO :: Int -> Int -> Int
quotO (I# a) (I# b) = I# (quotInt# a b)

{-# NOINLINE remO #-}
remO :: Int -> Int -> Int
remO (I# a) (I# b) = I# (remInt# a b)

{-# NOINLINE result #-}
result :: Int
result =
  case negO minI of
    I# a ->
      case addO maxI (I# 1#) of
        I# b ->
          case subO minI (I# 1#) of
            I# c ->
              case mulO maxI (I# 2#) of
                I# d ->
                  case quotO minI (I# (-1#)) of
                    I# e ->
                      case remO minI (I# (-1#)) of
                        I# f ->
                          case quotO (I# (-7#)) (I# 3#) of
                            I# g ->
                              case remO (I# (-7#)) (I# 3#) of
                                I# h ->
                                  case quotO (I# 7#) (I# (-3#)) of
                                    I# i ->
                                      case remO (I# 7#) (I# (-3#)) of
                                        I# j ->
                                          I# (a +# b +# c +# d +# e +# f
                                              +# g +# h +# i +# j)
