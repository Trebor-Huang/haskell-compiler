module Utils where
import GHC.Plugins
import GHC.Builtin.PrimOps
import Data.Int (Int64)
import qualified Data.ByteString.Char8 as BS

findResult :: [(Id, a)] -> (Id, a)
findResult prog = case filter ((== "result") . getOccString . fst) prog of
  [(x, t)] -> (x, t)
  _ -> error "Program requires \"result\" as entry point."

pattern VInt :: Integer -> Literal
pattern VInt m = LitNumber LitNumInt m

evalPrimOpLit :: PrimOp -> [Literal] -> Literal
evalPrimOpLit op = case op of
  IntAddOp -> int2 (+)
  IntSubOp -> int2 (-)
  IntMulOp -> int2 (*)
  IntQuotOp -> intQuot
  IntRemOp -> intRem
  IntNegOp -> int1 negate
  IntEqOp -> cmp (==)
  IntNeOp -> cmp (/=)
  IntLtOp -> cmp (<)
  IntLeOp -> cmp (<=)
  IntGtOp -> cmp (>)
  IntGeOp -> cmp (>=)
  _ -> error "Unhandled PrimOp"
  where
    int2 f [VInt m, VInt n] =
      VInt . toInteger $ f (fromInteger m :: Int64) (fromInteger n :: Int64)
    int2 _ _ = error "Wrong arity"
    int1 f [VInt m] = VInt . toInteger $ f (fromInteger m :: Int64)
    int1 _ _ = error "Wrong arity"
    intQuot [VInt m, VInt n] =
      let a = fromInteger m :: Int64
          b = fromInteger n :: Int64
      in VInt . toInteger $
           if a == minBound && b == -1 then minBound else quot a b
    intQuot _ = error "Wrong arity"
    intRem [VInt m, VInt n] =
      let a = fromInteger m :: Int64
          b = fromInteger n :: Int64
      in VInt . toInteger $
           if a == minBound && b == -1 then 0 else rem a b
    intRem _ = error "Wrong arity"
    cmp (==>) [VInt m, VInt n] = VInt (if m ==> n then 1 else 0)
    cmp _ _ = error "Wrong arity"

emitPrimOp :: PrimOp -> [String] -> String
emitPrimOp op args = case (op, args) of
  (IntAddOp, [a, b]) -> arith "+" a b
  (IntSubOp, [a, b]) -> arith "-" a b
  (IntMulOp, [a, b]) -> arith "*" a b
  (IntQuotOp, [a, b]) -> quotC a b
  (IntRemOp, [a, b]) -> remC a b
  (IntNegOp, [a]) -> negC a
  (IntEqOp, [a, b]) -> cmp "==" a b
  (IntNeOp, [a, b]) -> cmp "!=" a b
  (IntLtOp, [a, b]) -> cmp "<" a b
  (IntLeOp, [a, b]) -> cmp "<=" a b
  (IntGtOp, [a, b]) -> cmp ">" a b
  (IntGeOp, [a, b]) -> cmp ">=" a b
  _ -> error $ "Unhandled PrimOp"
  where
    -- idk what I'm doing just defensive string concatenation ig
    signed x = "((long long)(" ++ x ++ "))"
    unsigned x = "((unsigned long long)(" ++ signed x ++ "))"
    arith o a b = "((Word)(" ++ unsigned a ++ " " ++ o ++ " " ++ unsigned b ++ "))"
    negC a = "((Word)(0ULL - " ++ unsigned a ++ "))"
    quotC a b =
      "((Word)((" ++ signed b ++ " == -1) ? (0ULL - " ++ unsigned a
        ++ ") : (" ++ signed a ++ " / " ++ signed b ++ ")))"
    remC a b =
      "((Word)((" ++ signed b ++ " == -1) ? 0 : ("
        ++ signed a ++ " % " ++ signed b ++ ")))"
    cmp o a b =
      "((Word)((" ++ signed a ++ " " ++ o ++ " " ++ signed b ++ ") ? 1 : 0))"


isPatError :: Id -> Bool
isPatError v = v == pAT_ERROR_ID

patErrorMessage :: String
patErrorMessage = "Non-exhaustive patterns in"

-- Untangle error strings
untangle :: BS.ByteString -> String -> String
untangle coded message = loc ++ ": " ++ message ++ details ++ "\n"
  where
    (loc, rest) = break (== '|') (BS.unpack coded)
    details = case rest of
      ('|':d) -> ' ' : d
      _ -> ""
