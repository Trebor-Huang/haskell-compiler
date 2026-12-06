{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module Lazy where
import GHC.Exts

{-# NOINLINE ignore #-}
ignore :: Int -> Int -> Int
ignore x _ = x

{-# NOINLINE loop #-}
loop :: Int
loop = loop

{-# NOINLINE lazyLet #-}
lazyLet :: Int -> Int
lazyLet x =
  let unused = loop
  in x

{-# NOINLINE result #-}
result :: Int
result =
  case ignore (I# 7#) loop of
    I# a ->
      case lazyLet (I# 5#) of
        I# b -> I# (a +# b)
