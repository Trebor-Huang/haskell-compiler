module STG.Compile (coreToSTG) where

import qualified GHC.Core as C
import qualified GHC.Plugins as P
import GHC.Plugins (Id, DataCon)
import GHC.Core.Multiplicity (scaledThing)
import GHC.Builtin.PrimOps
import GHC.Types.Id.Make
import GHC.Core.FVs (exprFreeIdsList)

import Control.Monad

import STG
import Utils

newtype STGM a = STGM { unSTGM :: P.UniqSM a }
  deriving (Functor, Applicative, Monad, P.MonadUnique)

data RCOItem = Boxed LambdaForm | Unboxed Expr
type RCOBinding = (Id, RCOItem)

isDataCase :: C.CoreExpr -> Bool
isDataCase scrut = case P.splitTyConApp_maybe (P.exprType scrut) of
  Just (tc, _) -> P.isDataTyCon tc
  Nothing -> False

-- Join points produces unboxed unit types which we drop
isUnitType :: P.Type -> Bool
isUnitType ty = case P.splitTyConApp_maybe ty of
  Just (tc, []) -> P.isUnboxedTupleTyCon tc
  _ -> False

-- For some reason not implemented in 9.12
collectValArgs :: C.CoreExpr -> (C.CoreExpr, [C.CoreExpr])
collectValArgs expr
  = go expr []
  where
    go (C.App f a) as
      | C.isValArg a, isUnitType (P.exprType a) = go f as
      | C.isValArg a  = go f (a:as)
      | otherwise   = go f as
    go (C.Cast f _) as = go f as
    go (C.Tick _ f) as = go f as
    go e         as = (e, as)

collectValBinders :: C.CoreExpr -> ([Id], C.CoreExpr)
collectValBinders = go []
  where
    go ids (C.Lam b e)
      | C.isId b, isUnitType (P.idType b) =
        if b `elem` exprFreeIdsList e
        then error "rco: unboxed unit passed as a value is not supported"
        else go ids e
    go ids (C.Lam b e) | C.isId b = go (b:ids) e
    go ids (C.Lam b e) | P.isTyVar b || P.isCoVar b = go ids e
    go ids (C.Cast e _) = go ids e
    go ids (C.Tick _ e) = go ids e
    go ids body = (reverse ids, body)

freshVar :: P.Type -> STGM Id
freshVar = P.mkSysLocalOrCoVarM (P.fsLit "~fv") P.ManyTy

-- strip one level of unused stuff
strip :: C.CoreExpr -> C.CoreExpr
strip (C.Cast e _) = strip e
strip (C.Tick _ e) = strip e
strip e = e

-- Boxed ones use lets, unboxed ones use cases
mkLets :: [Global] -> [RCOBinding] -> Expr -> Expr
mkLets globals bds expr = foldr go expr bds
  where
    go (x, Boxed lf) body = Let (x, lf) body
    go (x, Unboxed sub) body =
      mkCase globals sub x Nothing (Just body) (PAlts [])

-- RCO to make an expression
rco :: [Id] -> C.CoreExpr -> STGM Expr
rco globals (strip -> expr) = case expr of
  C.Lit l -> return $ Lit l
  C.Var v -> rcoVarApp globals v [] (P.idType v)
  C.App {} ->
    let (fun, args) = collectValArgs expr in
    case fun of
      C.Var v
        | isPatError v -> rcoPatError args
        | otherwise -> rcoVarApp globals v args (P.exprType expr)
      _ -> rcoNonVarApp globals fun args
  C.Lam {} -> do
    lf <- rcoLF globals expr
    v <- freshVar (P.exprType expr)
    return $ Let (v, lf) (App v [])
  C.Let (C.NonRec x rhs) body ->
    -- See Note [Core let-can-float invariant]
    if P.isBoxedType (P.idType x)
    then do
      lf <- rcoLF globals rhs
      body' <- rco globals body
      return $ mkLets globals [(x, Boxed lf)] body'
    else do
      r <- rco globals rhs
      body' <- rco globals body
      return $ mkLets globals [(x, Unboxed r)] body'
  C.Let (C.Rec bds) body -> do
    let vars = map fst bds
    lfs <- mapM (\(_, rhs) -> rcoLF globals rhs) bds
    body' <- rco globals body
    return $ LetRec (zip vars lfs) body'
  C.Case scrut b _ alts -> do
    -- the scrutinee
    rscrut <- rco globals scrut
    -- the default branch
    def <- case [rhs | C.Alt C.DEFAULT _ rhs <- alts] of
      [rhs] -> Just <$> rco globals rhs
      [] -> return Nothing
      _ -> error "rco: multiple default clauses"
    -- am I AAlt or PAlt?
    alts' <- if isDataCase scrut
    then AAlts <$>
      forM [(c, bs, rhs) | C.Alt (C.DataAlt c) bs rhs <- alts]
      \(c, bs, rhs) -> do
        e <- rco globals rhs
        return (c, filter P.isId bs, e)
    else PAlts <$>
      forM [(l, rhs) | C.Alt (C.LitAlt l) _ rhs <- alts]
      \(l, rhs) -> (l,) <$> rco globals rhs
    return $ mkCase globals rscrut b Nothing def alts'
  C.Coercion _ -> return $ App coercionTokenId []
  -- we probably won't support coercions
  -- see "Equality proofs and deferred type errors"
  _ -> error "rco: unsupported"

-- An application whose head is not a variable.
rcoNonVarApp :: [Id] -> C.CoreExpr -> [C.CoreExpr] -> STGM Expr
rcoNonVarApp globals fun args = do
  (bssFun, funAtom) <- rcoAtom globals fun
  (bssArgs, atoms) <- mapAndUnzipM (rcoAtom globals) args
  case funAtom of
    AVar f -> return $ mkLets globals
      (bssFun ++ concat bssArgs) (App f atoms)
    ALit _ -> error "rco: applying a literal"

-- An application whose head is a variable, possibly a constructor or primop.
rcoVarApp :: [Id] -> Id -> [C.CoreExpr]
  -> P.Type -> STGM Expr
rcoVarApp globals v args ty
  -- saturate if constructor/primop
  | Just c <- P.isDataConId_maybe v
    = rcoSatApp globals (Left c)
      (map scaledThing $ P.dataConRepArgTys c) ty args
  | Just p <- P.isPrimOpId_maybe v
    = let (_, argtys, _, _, _) = primOpSig p in
      rcoSatApp globals (Right p)
        argtys ty args
  -- otherwise just keep it as is
  | isPatError v = error "rco: unsaturated patError"
  | otherwise = do
    (bss, atoms) <- mapAndUnzipM (rcoAtom globals) args
    return $ mkLets globals (concat bss) (App v atoms)

rcoSatApp :: [Id] -> Either DataCon PrimOp
  -> [P.Type] -> P.Type  -- the argument types and the expected entire type
  -> [C.CoreExpr] -> STGM Expr
rcoSatApp globals o arity ty args = do
  (bss, atoms) <- mapAndUnzipM (rcoAtom globals) args
  case compare (length args) (length arity) of
    EQ -> return $ mkLets globals
      (concat bss) (either Cons Prim o atoms)
    LT -> do
      lf <- rcoSat globals [] o arity atoms
      v <- freshVar ty
      return $ mkLets globals (concat bss) $ Let (v, lf) (App v [])
    GT -> error "rco: over-saturated data constructor or primitive operation"

rcoSat :: [Id] -> [Id]
  -> Either DataCon PrimOp -> [P.Type] -> [Atom] -> STGM LambdaForm
rcoSat globals abstr o arity args = do
  xs <- mapM freshVar (drop (length args) arity)
  -- partial applications are always non-updatable
  return $ mkLF globals Nothing False (abstr ++ xs) $
    either Cons Prim o (args ++ map AVar xs)

-- rco requiring an atom
rcoAtom :: [Id] -> C.CoreExpr -> STGM ([RCOBinding], Atom)
rcoAtom globals (strip -> expr) = case expr of
  C.Lit l -> return ([], ALit l)
  C.Var v
    -- data constructors and primitive operators has to be saturated
    | Just _ <- P.isDataConId_maybe v -> bindAtom expr
    | Just _ <- P.isPrimOpId_maybe v -> bindAtom expr
    | otherwise -> return ([], AVar v)
  C.Type _ -> error "rcoAtom: encountered a type"
  _ -> bindAtom expr
  where
    bindAtom e = let ty = P.exprType e in
      if P.isBoxedType ty then do
        lf <- rcoLF globals e
        v <- freshVar ty
        return ([(v, Boxed lf)], AVar v)
      else do
        re <- rco globals e
        v <- freshVar ty
        return ([(v, Unboxed re)], AVar v)

-- Collect binders
rcoLF :: [Id] -> C.CoreExpr -> STGM LambdaForm
rcoLF globals (collectValBinders -> (bds, body)) = do
  let (fun, args) = collectValArgs body
  -- for the boring path, if there are no binders, we can make this a thunk
  let boring = mkLF globals Nothing (null bds) bds <$> rco globals body
  (bss, atoms) <- mapAndUnzipM (rcoAtom globals) args
  case fun of
    C.Var v
      | Just c <- P.isDataConId_maybe v -> do
        lf <- rcoSatLF globals bds (concat bss)
          (Left c) (map scaledThing $ P.dataConRepArgTys c) atoms boring
        return lf {  -- constructors never benefit from updates
          updatable = False
        }
      | Just p <- P.isPrimOpId_maybe v ->
        let (_, argtys, _, _, _) = primOpSig p in
        rcoSatLF globals bds (concat bss)
          (Right p) argtys atoms boring
    _ -> boring


rcoSatLF :: [Id] -> [Id] -> [RCOBinding]
  -> Either DataCon PrimOp -> [P.Type] -> [Atom]
  -> STGM LambdaForm -> STGM LambdaForm
rcoSatLF globals bds bs o arity atoms backup =
  case compare (length atoms) (length arity) of
  LT -> do
    lf <- rcoSat globals bds o arity atoms
    return lf {
      lfbody = mkLets globals bs $ lfbody lf
    }
  GT -> error "rco: over-saturated data constructor or primitive operation"
  EQ -> backup

rcoPatError :: [C.CoreExpr] -> STGM Expr
rcoPatError [strip -> C.Lit (P.LitString coded)] =
  return $ Error $ untangle coded patErrorMessage
rcoPatError _ = error "rco: patError must be applied to a string literal"

coreToSTG' :: C.CoreProgram -> STGM Program
coreToSTG' binds = concat <$> mapM bindToSTG binds
  where
    topIds = concatMap bindIds binds

    bindIds (C.NonRec x _) = [x]
    bindIds (C.Rec bds) = map fst bds

    bindToSTG (C.NonRec x rhs) = do
      lf <- rcoLF topIds rhs
      return [(x, lf)]
    bindToSTG (C.Rec bds) = do
      lfs <- mapM (\(_, rhs) -> rcoLF topIds rhs) bds
      return $ zip (map fst bds) lfs

coreToSTG :: C.CoreProgram -> IO Program
coreToSTG binds = do
  us <- P.mkSplitUniqSupply 's'
  return $ P.initUs_ us (unSTGM (coreToSTG' binds))
