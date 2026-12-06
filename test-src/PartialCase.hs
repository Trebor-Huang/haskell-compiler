{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module PartialCase where
import GHC.Exts

{-# NOINLINE add #-}
add :: Int -> Int -> Int
add (I# a) (I# b) = I# (a +# b)

{-# NOINLINE apply1 #-}
apply1 :: (Int -> Int) -> Int -> Int
apply1 f x = f x

{-# NOINLINE result #-}
result :: Int
result =
  case add (I# 3#) of
    f ->
      case apply1 f (I# 4#) of
        I# a ->
          case apply1 f (I# 5#) of
            I# b -> I# (a +# b)
