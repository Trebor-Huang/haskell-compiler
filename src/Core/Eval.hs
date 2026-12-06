module Core.Eval where

import GHC.Plugins
import GHC.Builtin.PrimOps

import Control.Monad
import Data.IORef

import Utils

evalProg :: CoreProgram -> IO Integer
evalProg prog = do
  env <- foldM evalBind [] prog
  let (_, v) = findResult env
  VCons _ [s] <- force v
  r <- force s
  case r of
    VLit (VInt n) -> return n
    _ -> error "Result has incorrect type"


data Val
  = VLit Literal
  | VClos Env Id CoreExpr
  | VCons DataCon [Val]
  | VPrimOp Int PrimOp [Val]  -- unsaturated primitive operations
  | VThunk (IORef Thunk)
  | VPatError
  | VErased
unVLit :: Val -> Literal
unVLit (VLit v) = v
unVLit _ = error "Expected Literal"

type Env = [(Id, Val)]

data Thunk
  = Unevaluated Env CoreExpr
  | Blackhole
  | Evaluated Val

force :: Val -> IO Val
force (VThunk ref) = do
  t <- readIORef ref
  case t of
    Evaluated v -> return v
    Blackhole -> error "<<<loop>>>"
    Unevaluated env expr -> do
      writeIORef ref Blackhole
      v <- eval env expr >>= force
      writeIORef ref (Evaluated v)
      return v
force v = return v

thunk :: Env -> CoreExpr -> IO Val
thunk _ (Type _) = return VErased
thunk _ (Coercion _) = return VErased
thunk env expr = do
  ref <- newIORef (Unevaluated env expr)
  return (VThunk ref)

eval :: Env -> CoreExpr -> IO Val
eval env = \case
  Var x
    | Just v <- lookup x env -> return v
    | Just c <- isDataConId_maybe x -> return $ VCons c []
    | Just p <- isPrimOpId_maybe x -> return $ VPrimOp (idArity x) p []
    | isPatError x -> return VPatError
    | otherwise ->
      error $ "Variable not found: " ++ showPprUnsafe x
  Lit l -> return $ VLit l
  App expr arg -> do
    val <- eval env expr >>= force
    case arg of
      Type _ -> return val
      Coercion _ -> return val
      _ -> do
        varg <- thunk env arg
        apply val varg
  Lam x f
    | isTyVar x || isCoVar x -> thunk ((x,VErased):env) f
    | otherwise -> return $ VClos env x f
  Let b e -> do
    env' <- evalBind env b
    eval env' e
  Case expr asx _ alts -> do
    val <- eval env expr >>= force
    evalAlt ((asx,val):env) val alts
  Cast expr _ -> eval env expr
  Tick _ expr -> eval env expr
  Type _ -> return VErased
  Coercion _ -> return VErased

apply :: Val -> Val -> IO Val
apply fun arg = case fun of
  VClos env' x f -> eval ((x,arg):env') f
  VCons c vs -> return $ VCons c (vs ++ [arg])
  VPrimOp n p vs -> do
    let vs' = vs ++ [arg]
    if length vs' >= n
    then VLit . evalPrimOpLit p . map unVLit <$> mapM force vs'
    else return $ VPrimOp n p vs'
  VThunk _ -> force fun >>= \v -> apply v arg
  VPatError -> do
    v <- force arg
    case v of
      VLit (LitString coded) -> error $ untangle coded patErrorMessage
      _ -> error "patError argument is not a string literal"
  _ -> error "Application to non-function"

evalBind :: Env -> CoreBind -> IO Env
evalBind env = \case
  NonRec x expr -> do
    val <- thunk env expr
    return ((x,val):env)
  Rec binds -> do
    refs <- forM binds $ \(x, _) -> do
      ref <- newIORef Blackhole
      return (x, ref)
    let env' = zipWith (\(x, ref) _ -> (x, VThunk ref)) refs binds ++ env
    forM_ (zip refs binds) $ \((_, ref), (_, expr)) ->
      writeIORef ref (Unevaluated env' expr)
    return env'

evalAlt :: Env -> Val -> [CoreAlt] -> IO Val
evalAlt env val alts =
  case matches of
    (con, bnds, branch, fields) : _ ->
      eval (zip (valueBinders con bnds) fields ++ env) branch
    [] -> case defaults of
      (bnds, branch) : _ -> eval (zip bnds [] ++ env) branch
      [] -> error "No branch"
  where
    matches = [(con, bnds, branch, fields) |
        Alt con bnds branch <- alts,
        con /= DEFAULT,
        Just fields <- [matchAlt val con]
      ]
    defaults = [(bnds, branch) | Alt DEFAULT bnds branch <- alts]

valueBinders :: AltCon -> [CoreBndr] -> [CoreBndr]
valueBinders (DataAlt _) = filter (\b -> not (isTyVar b) && not (isCoVar b))
valueBinders _ = const []

matchAlt :: Val -> AltCon -> Maybe [Val]
matchAlt _ DEFAULT = Just []
matchAlt (VLit l1) (LitAlt l2) | l1 == l2 = Just []
matchAlt (VCons c1 ps) (DataAlt c2) | c1 == c2 = Just ps
matchAlt _ _ = Nothing
