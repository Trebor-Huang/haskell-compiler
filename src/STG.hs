module STG (
  Program, Binding, Global,
  LambdaForm (..), mkLF,
  Expr (..), mkCase, mkStdCons,
  Alts (..), Atom (..),
  freeIdsExpr, freeIdsLF
) where

import GHC.Plugins
  (Id, Literal(..), DataCon, mkTemplateLocals, dataConRepArgTys)
import GHC.Builtin.PrimOps
import GHC.Core.Multiplicity (scaledThing)

import qualified Data.Set as S

import Utils

type Program = [Binding]
type Binding = (Id, LambdaForm)
type Global = Id

data LambdaForm = LambdaForm {
  lffv :: [Id],  -- free variables (excluding global constants)
  updatable :: !Bool,
  -- ^ true for thunks (i.e. empty argument list, but not
  -- a partial application or a constructor)
  lfbv :: [Id],  -- bound variables by the lambda
  lfbody :: Expr
}

-- Computes (or debug checks) the list of free variables for you
mkLF :: [Global] -> Maybe [Id] -> Bool -> [Id] -> Expr -> LambdaForm
mkLF globals mfv upd bv body =
  let fvs = S.filter (`notElem` bv) $ freeIdsExpr globals body
      cfv = case mfv of
        Nothing -> S.toList fvs
        Just fv -> if not (all (`elem` fv) fvs)
          then error "Incorrect lambda free variables"
          else fv
  in if upd && not (null bv)
    then error "Updatable closure with bound variable"
    else LambdaForm {
      lffv = cfv,
      updatable = upd,
      lfbv = bv,
      lfbody = body
    }

data Expr
  = Let Binding Expr
  | LetRec [Binding] Expr
  | Case
    Expr -- scrutinee
    (Maybe Id) -- scrutinee binder
    [Id]
    -- ^ the set of free variables of the branches (except the scrutinee binder)
    (Maybe Expr) -- the default branch
    Alts
  | App Id [Atom]
  | Cons DataCon [Atom]
  | Prim PrimOp [Atom]
  | Lit Literal
  | Error String

-- Computes the list of free variables, and checks whether the default is needed
mkCase :: [Global] -> Expr -> Id -> Maybe [Id] -> Maybe Expr -> Alts -> Expr
mkCase globals scrut bnd fvs def alts =
  let fvclause =
        maybe S.empty (freeIdsExpr globals) def `S.union`
        freeIdsAlts globals alts
      bndUsed = bnd `S.member` fvclause
      fvc = case fvs of
        Nothing -> S.toList $ S.delete bnd fvclause
        Just fv -> if not (all (`elem` fv) fvclause)
          then error "Incorrect lambda free variables"
          else fv
  in Case scrut
    (if bndUsed then Just bnd else Nothing)
    fvc def alts

mkStdCons :: DataCon -> Int -> LambdaForm
mkStdCons c n = if n == length vars then
  LambdaForm {
    lffv = vars,
    updatable = False,
    lfbv = [],
    lfbody = Cons c (map AVar vars)
  } else error "Incorrect number of variables"
  where vars = mkTemplateLocals $ map scaledThing (dataConRepArgTys c)

data Alts
  = PAlts [(Literal, Expr)]
  | AAlts [(DataCon, [Id], Expr)]

data Atom = AVar Id | ALit Literal

freeIdsExpr :: [Global] -> Expr -> S.Set Id
freeIdsExpr globals = \case
  Let (x,lf) expr ->
    S.delete x (freeIdsExpr globals expr) `S.union` freeIdsLF globals lf
  LetRec (unzip -> (xs, lfs)) expr ->
    S.filter (`notElem` xs) $ S.unions $
      freeIdsExpr globals expr : map (freeIdsLF globals) lfs
  Case scrut bd fvs def alts ->
    let fvscr = freeIdsExpr globals scrut
        removeBd = maybe id S.delete bd
        fvdef = maybe S.empty (freeIdsExpr globals) def
        fvalt = freeIdsAlts globals alts
        fvchk = removeBd (fvdef `S.union` fvalt)
    in if debugCheck && not (all (`elem` fvs) fvchk)
      then error "Impossible: Incorrect Case free variables"
      else fvscr `S.union` S.fromList fvs
  App f args
    | isPatError f -> freeIdsAtoms globals args
    | f `elem` globals -> freeIdsAtoms globals args
    | otherwise -> S.insert f (freeIdsAtoms globals args)
  Cons _ args -> freeIdsAtoms globals args
  Prim _ args -> freeIdsAtoms globals args
  Lit _ -> S.empty
  Error _ -> S.empty

freeIdsLF :: [Global] -> LambdaForm -> S.Set Id
freeIdsLF globals lf =
  let fvs = S.filter (`notElem` lfbv lf) $ freeIdsExpr globals (lfbody lf)
  in if debugCheck && not (all (`elem` lffv lf) fvs)
    then error "Impossible: Incorrect lambda free variables"
    else S.fromList (lffv lf)

freeIdsAtoms :: [Global] -> [Atom] -> S.Set Id
freeIdsAtoms globals = flip foldr S.empty \case
  ALit _ -> id
  AVar f
    | isPatError f -> id
    | f `elem` globals -> id
    | otherwise -> S.insert f

freeIdsAlts :: [Global] -> Alts -> S.Set Id
freeIdsAlts globals = \case
  PAlts palts -> S.unions $ map (freeIdsExpr globals . snd) palts
  AAlts aalts -> S.unions $
    map (\(_, vs, body) -> S.filter (`notElem` vs) $ freeIdsExpr globals body)
      aalts

debugCheck :: Bool
debugCheck = False
