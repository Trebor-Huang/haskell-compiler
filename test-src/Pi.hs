{-# LANGUAGE NoImplicitPrelude, MagicHash #-}

module Pi where

import GHC.Exts

infixr 5 ++
infixl 6 +, -
infixl 7 *
infix  4 ==, <=

(+), (-), (*), quot, rem :: Int -> Int -> Int
(I# a) + (I# b)    = I# (a +# b)
(I# a) - (I# b)    = I# (a -# b)
(I# a) * (I# b)    = I# (a *# b)
quot (I# a) (I# b) = I# (quotInt# a b)
rem  (I# a) (I# b) = I# (remInt# a b)

(==), (<=) :: Int -> Int -> Bool
(I# a) == (I# b) = case a ==# b of
  0# -> False
  1# -> True
(I# a) <= (I# b) = case a <=# b of
  0# -> False
  1# -> True

{-# NOINLINE (++) #-}
(++) :: [a] -> [a] -> [a]
[] ++ ys = ys
(x : xs) ++ ys = x : (xs ++ ys)

{-# NOINLINE reverse #-}
reverse :: [a] -> [a]
reverse xs = revOnto xs []

{-# NOINLINE revOnto #-}
revOnto :: [a] -> [a] -> [a]
revOnto [] acc = acc
revOnto (y : ys) acc = revOnto ys (y : acc)

{-# NOINLINE take #-}
take :: Int -> [a] -> [a]
take n xs =
  if n <= 0
  then []
  else case xs of
    [] -> []
    (y : ys) -> y : take (n - 1) ys

type Big = [Int]

-- n zero limbs
{-# NOINLINE zeros #-}
zeros :: Int# -> Big
zeros 0# = []
zeros n = I# 0# : zeros (n -# 1#)

{-# NOINLINE isZero #-}
isZero :: Big -> Bool
isZero [] = True
isZero (x : xs) = if x == 0 then isZero xs else False

{-# NOINLINE addBig #-}
addBig :: Big -> Big -> Big
addBig xs ys = addRev 0# (reverse xs) (reverse ys) []

{-# NOINLINE addRev #-}
addRev :: Int# -> Big -> Big -> Big -> Big
addRev c (I# x : []) (I# y : []) acc = I# ((x +# y) +# c) : acc
addRev c (I# x : xs) (I# y : ys) acc =
  case (x +# y) +# c of
    s -> addRev (quotInt# s 10000#) xs ys (I# (remInt# s 10000#) : acc)
addRev _ _ _ acc = acc

-- Multiply a bignum by a small non-negative Int (same carry scheme).
{-# NOINLINE mulSmall #-}
mulSmall :: Int -> Big -> Big
mulSmall (I# k) xs = mulRev k 0# (reverse xs) []

{-# NOINLINE mulRev #-}
mulRev :: Int# -> Int# -> Big -> Big -> Big
mulRev k c (I# x : []) acc = I# ((x *# k) +# c) : acc
mulRev k c (I# x : xs) acc =
  case (x *# k) +# c of
    s -> mulRev k (quotInt# s 10000#) xs (I# (remInt# s 10000#) : acc)
mulRev _ _ _ acc = acc

{-# NOINLINE divSmall #-}
divSmall :: Int -> Big -> Big
divSmall (I# d) xs = divGo d 0# xs

{-# NOINLINE divGo #-}
divGo :: Int# -> Int# -> Big -> Big
divGo _ _ [] = []
divGo d r (I# x : xs) =
  case (r *# 10000#) +# x of
    cur -> I# (quotInt# cur d) : divGo d (remInt# cur d) xs

-- Pi as a bignum with the given total number of limbs (integer part included).
{-# NOINLINE eulerPi #-}
eulerPi :: Int -> Big
eulerPi (I# len) = go 1 start start
  where
    start :: Big
    start = I# 2# : zeros (len -# 1#)

    -- k: term index, t: current term t_k-1, s: running sum
    go :: Int -> Big -> Big -> Big
    go k t s = case divSmall (2 * k + 1) (mulSmall k t) of
      t' -> if isZero t'
        then s
        else case addBig s t' of
          (h : rest) -> go (k + 1) t' (h : rest)
          [] -> []

-- Split a limb into its four decimal digits.
limbDigits :: Int -> [Int]
limbDigits x =
  [quot x 1000, rem (quot x 100) 10, rem (quot x 10) 10, rem x 10]

digitsOf :: Big -> [Int]
digitsOf [] = []
digitsOf (x : xs) = limbDigits x ++ digitsOf xs

-- The first n decimal digits of pi, counting the leading 3: [3,1,4,1,5,9,...]
-- Two extra limbs are computed as guard limbs against truncation error.
piDigits :: Int -> [Int]
piDigits n =
  case eulerPi (quot (n + 2) 4 + 3) of
    []           -> []
    (i : fracs)  -> take n (i : digitsOf fracs)

result :: Int  -- No IO output for now
result = case piDigits 5 of
  [x1,x2,x3,x4,x5] -> x1*10000 + x2*1000 + x3*100 + x4*10 + x5
  _ -> result
