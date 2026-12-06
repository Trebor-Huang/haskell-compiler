{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module DefaultOnly where
import GHC.Exts

data T = A Int | B

{-# NOINLINE dataDefault #-}
dataDefault :: T -> Int
dataDefault t = case t of
  _ -> I# 1#

{-# NOINLINE intDefault #-}
intDefault :: Int -> Int
intDefault x = case x of
  _ -> I# 2#

{-# NOINLINE primDefault #-}
primDefault :: Int# -> Int
primDefault x = case x of
  _ -> I# 3#

{-# NOINLINE result #-}
result :: Int
result =
  case dataDefault (A (I# 7#)) of
    I# a ->
      case intDefault (I# 8#) of
        I# b ->
          case primDefault 9# of
            I# c -> I# (a *# 100# +# b *# 10# +# c)
