{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module SplitPartial where
import GHC.Exts

{-# NOINLINE g #-}
g :: Int -> Int# -> Int
g (I# a) b = I# (a +# b)

{-# NOINLINE k #-}
k :: Int# -> Int -> Int
k a (I# b) = I# (a +# b)

{-# NOINLINE result #-}
result :: Int
result =
  case g (I# 3#) of
    f ->
      case f 4# of
        I# a ->
          case k 5# of
            h ->
              case h (I# 6#) of
                I# b -> I# (a +# b)
