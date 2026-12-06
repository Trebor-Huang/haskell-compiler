module STG.Eval where

import qualified GHC.Plugins as P
import GHC.Plugins (Id, Literal(..), DataCon)
import GHC.Builtin.PrimOps
import GHC.Types.Id.Make

import Data.IORef
import Control.Monad

import STG
import Utils

-------- Interpreter --------
-- Note: this interpreter doesn't respect unboxedness or the free variable
-- annotations. See STGMachine for the more correct interpreter.

evalProg :: Program -> IO Integer
evalProg prog = do
  env <- evalBinds [] prog
  let (_, v) = findResult env
  VCons _ [s] <- force v
  r <- force s
  case r of
    VLit (VInt n) -> return n
    _ -> error "Result has incorrect type"

zipTail :: [a] -> [b] -> ([(a, b)], [a], [b])
zipTail xs [] = ([], xs, [])
zipTail [] ys = ([], [], ys)
zipTail (x:xs) (y:ys) =
  let (xys, tla, tlb) = zipTail xs ys in
    ((x,y):xys, tla, tlb)

data Val
  = VLit Literal
  | VCons DataCon [Val]
  | VClos Env [Id] Expr
  | VThunk (IORef Thunk)
  | VToken

type Env = [(Id, Val)]

resolve :: Env -> Id -> Val
resolve env v
  | v == coercionTokenId = VToken
  | Just val <- lookup v env = val
  | otherwise = error $
    "STG: Impossible: unrecognized variable: " ++ P.showPprUnsafe v
    ++ "\nCurrent environment: " ++ P.showPprUnsafe (map fst env)

evalAtom :: Env -> Atom -> Val
evalAtom env = \case
  AVar v -> resolve env v
  ALit l -> VLit l

eval :: Env -> Expr -> IO Val
eval env = \case
  Let (v, lf) expr -> do
    val <- evalLF env lf
    eval ((v,val):env) expr
  LetRec bds expr -> do
    env' <- evalBinds env bds
    eval env' expr
  Case expr bnd _ def alts -> do
    val <- force =<< eval env expr
    let env' = case bnd of
          Nothing -> env
          Just v -> (v,val) : env
    evalAlts env' def alts val
  App f args -> apply (resolve env f) (evalAtom env <$> args)
  Cons c args -> return $ VCons c $ map (evalAtom env) args
  Prim p args -> evalPrimOp p <$> mapM (force . evalAtom env) args
  Lit l -> return $ VLit l
  Error s -> error s

-- let
evalLF :: Env -> LambdaForm -> IO Val
evalLF env lf = if null (lfbv lf) then
    thunk env (lfbody lf)
  else
    return $ VClos env (lfbv lf) (lfbody lf)

-- letrec
evalBinds :: Env -> [Binding] -> IO Env
evalBinds env bds = do
  let vars = map fst bds
  let lfs = map snd bds
  refs <- mapM (const (newIORef Blackhole)) vars
  let hs = zip vars (map VThunk refs)
  vals <- mapM (evalLF (hs ++ env)) lfs
  zipWithM_ (\ref val -> writeIORef ref (Evaluated val)) refs vals
  return $ zip vars vals ++ env

apply :: Val -> [Val] -> IO Val
apply vf args = force vf >>= \case
  VClos env' vs body -> case zipTail vs args of
    (va, [], []) -> eval (va ++ env') body
    (va, vs', []) -> return $ VClos (va ++ env') vs' body
    (va, [], args') -> do
      result <- eval (va ++ env') body
      apply result args'
    _ -> undefined
  v | null args -> return v
    | otherwise -> error "STG: Applying to non-function"

data Thunk
  = Blackhole
  | Evaluated Val
  | Unevaluated Env Expr

thunk :: Env -> Expr -> IO Val
thunk env expr = VThunk <$> newIORef (Unevaluated env expr)

force :: Val -> IO Val
force (VThunk ref) = readIORef ref >>= \case
  Blackhole -> error "<<<loop>>>"
  Evaluated v -> force v
  Unevaluated env expr -> do
    writeIORef ref Blackhole
    result <- eval env expr
    writeIORef ref (Evaluated result)
    force result

force v = return v


-- Assumes the value is forced
evalPrimOp :: PrimOp -> [Val] -> Val
evalPrimOp op = VLit . evalPrimOpLit op . map unVLit
  where
    unVLit (VLit n) = n
    unVLit _ = error "STG: Expected literal"


-- Assumes the value is forced
evalAlts :: Env -> Maybe Expr -> Alts -> Val -> IO Val
evalAlts env def alts arg = do
  case (alts, arg) of
    (PAlts brs, VLit l) ->
      case [b | (l', b) <- brs, l == l'] of
        [] -> tryDefault
        (b:_) -> eval env b
    (AAlts brs, VCons c args) ->
      case [(vs, b) | (c', vs, b) <- brs, c == c'] of
        [] -> tryDefault
        ((vs, b):_) -> eval (zip vs args ++ env) b
    _ -> error "STG: Case expression type incorrect"
  where
    tryDefault :: IO Val
    tryDefault = case def of
      Just d -> eval env d
      Nothing -> error "STG: Impossible: no matching clauses"
