{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module PrimOps where
import GHC.Exts

{-# NOINLINE cmpEq #-}
cmpEq :: Int -> Int -> Int
cmpEq (I# a) (I# b) = case a ==# b of { 1# -> I# 1#; _ -> I# 0# }

{-# NOINLINE cmpNe #-}
cmpNe :: Int -> Int -> Int
cmpNe (I# a) (I# b) = case a /=# b of { 1# -> I# 1#; _ -> I# 0# }

{-# NOINLINE cmpLt #-}
cmpLt :: Int -> Int -> Int
cmpLt (I# a) (I# b) = case a <# b of { 1# -> I# 1#; _ -> I# 0# }

{-# NOINLINE cmpLe #-}
cmpLe :: Int -> Int -> Int
cmpLe (I# a) (I# b) = case a <=# b of { 1# -> I# 1#; _ -> I# 0# }

{-# NOINLINE cmpGt #-}
cmpGt :: Int -> Int -> Int
cmpGt (I# a) (I# b) = case a ># b of { 1# -> I# 1#; _ -> I# 0# }

{-# NOINLINE cmpGe #-}
cmpGe :: Int -> Int -> Int
cmpGe (I# a) (I# b) = case a >=# b of { 1# -> I# 1#; _ -> I# 0# }

{-# NOINLINE three #-}
three :: Int -> Int
three (I# n) = I# (quotInt# ((n -# 10#) *# 3#) 4#)

{-# NOINLINE result #-}
result :: Int
result =
  case cmpEq (I# 3#) (I# 3#) of
    I# a ->
      case cmpNe (I# 3#) (I# 3#) of
        I# b ->
          case cmpLt (I# (-1#)) (I# 0#) of
            I# c ->
              case cmpLe (I# 0#) (I# (-1#)) of
                I# d ->
                  case cmpGt (I# 0#) (I# (-1#)) of
                    I# e ->
                      case cmpGe (I# 5#) (I# 5#) of
                        I# f ->
                          case three (I# 20#) of
                            I# g ->
                              I# (a *# 100000# +# b *# 10000# +# c *# 1000#
                                  +# d *# 100# +# e *# 10# +# f +# g)
