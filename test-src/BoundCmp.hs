{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module BoundCmp where
import GHC.Exts

{-# NOINLINE minI #-}
minI :: Int
minI = I# (-9223372036854775808#)

{-# NOINLINE maxI #-}
maxI :: Int
maxI = I# 9223372036854775807#

{-# NOINLINE lt #-}
lt :: Int -> Int -> Int
lt (I# a) (I# b) = case a <# b of { 1# -> I# 1#; _ -> I# 0# }

{-# NOINLINE gt #-}
gt :: Int -> Int -> Int
gt (I# a) (I# b) = case a ># b of { 1# -> I# 1#; _ -> I# 0# }

{-# NOINLINE eq #-}
eq :: Int -> Int -> Int
eq (I# a) (I# b) = case a ==# b of { 1# -> I# 1#; _ -> I# 0# }

{-# NOINLINE result #-}
result :: Int
result =
  case lt minI maxI of
    I# a ->
      case gt maxI minI of
        I# b ->
          case eq minI minI of
            I# c -> I# (a *# 100# +# b *# 10# +# c)
