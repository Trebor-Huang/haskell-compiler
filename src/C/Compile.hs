module C.Compile where

import qualified GHC.Plugins as P
import GHC.Plugins (DataCon, Id, Literal (..))

import Control.Monad
import Control.Monad.State.Strict
import Control.Monad.Reader
import Text.Printf
import Data.List
import Data.Char (ord)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Debug.Trace

import Utils
import STG
import qualified C.Emit as E

type Text = String  -- TODO replace with Text

type CBlock = [CStmt]
data CStmt
  = CStmt Text
  | CBlock CBlock
type CIdent = Text
type CLabel = Text
data CPos  -- positions of values (either a literal or a pointer)
  = InLocal CIdent  -- there is a local variable holding it
  | OnStack Int  -- it is above (not in!) the stack, 0 is the top
  | InNode Int -- it is in m_node->slots[i]
  | Node -- this is the closure (Word)m_node
  | RVal -- this is in m_rval
  | Immediate Literal
  | Static CIdent  -- this is a toplevel
  deriving Eq
-- TODO over check that for each transition rule that keeps the environment
-- whether we accidentally overwrite the environment (stack and node)


emitPos :: CPos -> Text
emitPos = \case
  InLocal x -> x
  OnStack i -> printf "m_stack[m_sp + %d]" i
  InNode i -> printf "((Closure*)m_node)->slots[%d]" i
  Node -> "(Word)m_node"
  RVal -> "(Word)m_rval"
  Immediate l -> emitLiteral l
  Static x -> printf "(Word)(&%s)" x

emitLiteral :: Literal -> Text
emitLiteral = \case
  LitNumber _ n -> printf "(Word)(long long)(%dLL)" n
  _ -> "(Word)0"

-- name mangling:
-- internal names are given a m_ prefix, and source file names are given v_

getCName :: Id -> String
getCName = P.zString . P.zEncodeFS . P.occNameMangledFS . P.occName

topName :: Id -> CIdent
topName name = "top_" ++ getCName name


-- Statically computed info table definition, will be compiled to
-- static InfoTable ⟨idefName⟩ = { .enter = &&..., .evac = &&..., .scav = &&... }
data InfoDef = InfoDef {
  idefName  :: CIdent,
  idefEnter :: CLabel
}

data CGenState = CGenState {
  cgBlocks  :: [(CLabel, CBlock)],
  cgInfos   :: [InfoDef],
  cgCons    :: [(DataCon, CIdent)],  -- maps to info table name
  cgNext    :: !Int,  -- to generate fresh label
  cgErrors  :: M.Map String CIdent  -- error messages as static C strings
}
type CGenRead = [Id] -- top level ids

newtype CGenM a = CGenM { unCGenM :: ReaderT CGenRead (State CGenState) a }
  deriving (Functor, Applicative, Monad, MonadState CGenState, MonadReader CGenRead)

-- generate a fresh name, used only in the current block
freshLocal :: Id -> CGenM CIdent
freshLocal = freshLocal' . ("m_" ++) . getCName

freshLocal' :: Text -> CGenM CIdent
freshLocal' prefix = do
  n <- gets cgNext
  modify \st -> st { cgNext = n + 1 }
  return $ prefix ++ "_" ++ show n

-- generates a fresh, global infotable name
freshInfo :: CGenM CIdent
freshInfo = do
  n <- gets cgNext
  modify \st -> st { cgNext = n + 1 }
  return $ "m_it_" ++ show n

freshLabel :: Text -> CGenM CLabel
freshLabel prefix = do
  n <- gets cgNext
  modify \st -> st { cgNext = n + 1 }
  return $ prefix ++ show n

registerBlock :: CLabel -> CBlock -> CGenM ()
registerBlock lab block = modify \st ->
  st { cgBlocks = cgBlocks st ++ [(lab, block)] }

registerInfo :: CIdent -> CLabel -> CGenM ()
registerInfo name enter = modify \st ->
  st { cgInfos = cgInfos st ++ [InfoDef name enter] }

type Env = [(Id, CPos)]

reportExternal :: Id -> CIdent
reportExternal v = trace
  ("Unknown constant: " ++ P.showPprUnsafe v)
  "m_it_external"

resolveTop :: [Id] -> Id -> CPos
resolveTop topIds v =
  if v `elem` topIds
  then Static (topName v)
  else Static (reportExternal v)

resolve :: Env -> Id -> CGenM CPos
resolve env v = case lookup v env of
  Just n -> return n  -- local variable
  Nothing -> do
    topIds <- ask
    return $ resolveTop topIds v

registerCon :: DataCon -> CGenM CIdent
registerCon c = do
  n <- gets (lookup c . cgCons)
  case n of
    Just name -> return name
    Nothing -> do
      lab <- freshLabel "L_con"
      iname <- freshInfo
      registerInfo iname lab
      modify \st -> st {
        cgCons = (c, iname) : cgCons st
      }
      registerBlock lab [
          CStmt $ printf "m_tag = %d;" (P.dataConTag c),
          CStmt "goto L_return_con;"
        ]
      return iname

registerError :: String -> CGenM CIdent
registerError msg = do
  errs <- gets cgErrors
  case M.lookup msg errs of
    Just n -> return n
    Nothing -> do
      n <- freshLocal' "m_err"
      modify \st -> st { cgErrors = M.insert msg n (cgErrors st) }
      return n

------ code fragments

allocClosure :: CIdent -> CIdent -> Int -> Int -> CStmt
allocClosure xname ref napp nfv = CStmt $
  printf "%s = (Word)m_new_node(&%s, %d, %d);"
    xname ref napp nfv

fillClosure :: CIdent -> [Text] -> CBlock
fillClosure xname vals = [CStmt $
  printf "((Closure*) %s)->slots[%d] = %s;"
    xname i v | (i, v) <- zip [0::Int ..] vals]

atomPos :: Env -> Atom -> CGenM CPos
atomPos env = \case
  ALit l -> return (Immediate l)
  AVar x -> resolve env x

checkOverflow :: Int -> CBlock
checkOverflow stackGrowth = [
    CStmt $ printf "if (m_sp + %d >= (size_t)STG_STACK_FRAMES)" stackGrowth,
    CBlock [CStmt "m_die(\"stack overflow\");"]
  ]

popUpdate :: CBlock
popUpdate = [
    CStmt "Closure *c = (Closure *)m_stack[m_p - 1];",
    CStmt "m_sp = m_p - 2;",
    CStmt "m_p = (size_t)m_stack[m_sp];",
    CStmt "c->info = &m_it_indirection;",
    CStmt "c->applied = 0;",
    CStmt "c->slots[0] = (Word)m_node;"
  ]

returnCon :: CBlock
returnCon = [
    CStmt "if (m_sp == 0)",
    CBlock [  -- we are done
      CStmt "printf(\"%lld\\n\", (long long)(intptr_t)m_node->slots[0]);",
      CStmt "return 0;"
    ],
    CStmt "if (m_p == m_sp)",  -- there is an update frame
    CBlock (popUpdate ++ [CStmt "goto L_return_con;"]),  -- try again
    CStmt "goto *(void *)m_stack[--m_sp];"  -- this is a case split frame
  ]

protectBlock :: [(CIdent, Int)] -> CBlock
protectBlock xs =
  [CStmt $ printf "Word %s;" x | (x, _) <- xs] ++
  [CStmt $ printf "%s = m_stack[m_sp + %d];" x pos | (x, pos) <- xs]

------ compiling each command

compileEval :: Env -> Expr -> CGenM CBlock
compileEval env = \case
  -- Allocate a closure, fill in its free variables, and continue.
  Let (x, lf) expr -> do
    ref <- compileLF lf
    xname <- freshLocal x
    let alloc = allocClosure xname ref 0 (length (lffv lf))
    fill <- fillClosure xname . map emitPos <$> mapM (resolve env) (lffv lf)
    rest <- compileEval ((x, InLocal xname) : env) expr
    return $ [CStmt $ printf "Word %s;" xname, alloc] ++ fill ++ rest

  LetRec (unzip -> (xs, lfs)) expr -> do
    refs <- mapM compileLF lfs
    names <- mapM freshLocal xs
    let env' = zip xs (map InLocal names) ++ env
    let decls = [CStmt $ printf "Word %s;" n | n <- names]
    let allocs = zipWith4 allocClosure
          names refs (repeat 0) (map (length . lffv) lfs)
    fills <- forM (zip names lfs) \(xname, lf) ->
      fillClosure xname . map emitPos <$> mapM (resolve env') (lffv lf)
    rest <- compileEval env' expr
    return (decls ++ allocs ++ concat fills ++ rest)

  -- Push a case frame (code pointer), then evaluate the scrutinee.
  -- Before we push the case frame, we actually want to push the fvs on stack.
  -- (We don't create a closure because this is never copied.)
  -- Then the L_case code pointer decreases the stack pointer and leaves
  -- fvs on stack in the environment.
  -- TODO one thing we could do is to try and not touch the current live
  -- variables on stack, but instead push into the free slots.
  Case scrut bnd fvs def alts -> do
    -- TODO computing this here seems adhoc
    let fvScrut = S.toList $ freeIdsExpr [] scrut

    fvPos <- mapM (resolve env) fvs
    fvScrutPos <- mapM (resolve env) fvScrut

    let stackGrowth = 1 + length fvPos
    -- free variables are pushed in order, so the first one is OnStack 0
    let overWritten = nub $
          [j | (i, OnStack j) <- zip [0..] fvPos, j < i] ++
          [j | OnStack j <- fvScrutPos, j < stackGrowth]
    -- and since we don't jump, we want to protect the variables of the scrutinee
    -- we can do this simply by pulling them into local variables
    owvars <- replicateM (length overWritten) (freshLocal' "x")
    let push (i :: Int) = \case {
      OnStack j | Just k <- elemIndex j overWritten ->
        CStmt $ printf "m_stack[m_sp + %d] = %s;" i (owvars !! k);
      pos -> CStmt $ printf "m_stack[m_sp + %d] = %s;" i (emitPos pos)
    }
    -- The environment the scrutinee will be in
    let updateEnv = \case {
      OnStack j | Just k <- elemIndex j overWritten ->
        InLocal (owvars !! k);
      OnStack j -> OnStack (j - stackGrowth);
      p -> p
    }
    let env' = map (\(x, pos) -> (x, updateEnv pos)) env

    caseLab <- compileAlts fvs bnd def alts
    next <- compileEval env' scrut

    return $ checkOverflow stackGrowth ++
      -- overwrite protection
      protectBlock (zip owvars overWritten) ++
      -- push free variables on stack
      zipWith push [0 ..] fvPos ++ [
        -- push continuation frame on stack
        CStmt $ printf "m_sp += %d;" stackGrowth,
        CStmt $ printf "m_stack[m_sp - 1] = (Word)(&&%s);" caseLab
      ] ++ next

  -- Push arguments (last argument first, so the first argument is on top)
  -- and enter the function closure.
  App f args -> do
    fpos <- resolve env f
    if not (P.isBoxedType (P.idType f))
    then if null args  -- it could be a literal, in which case we return
      then return $ compileRetLit $ emitPos fpos
      else error $ "C: applying an unboxed value " ++ P.showPprUnsafe f
    else do
      argPos <- mapM (atomPos env) (reverse args)
      let stackGrowth = length args
      let overWritten = nub $
            [j | OnStack j <- [fpos], j < stackGrowth] ++
            [j | (i, OnStack j) <- zip [0..] argPos, j < i]
      owvars <- replicateM (length overWritten) (freshLocal' "x")
      let push (i :: Int) = \case {
        OnStack j | Just k <- elemIndex j overWritten ->
          CStmt $ printf "m_stack[m_sp + %d] = %s;" i (owvars !! k);
        pos ->
          CStmt $ printf "m_stack[m_sp + %d] = %s;" i (emitPos pos)
      }
      let fpos' = case fpos of {
        OnStack j | Just k <- elemIndex j overWritten -> InLocal (owvars !! k);
        pos -> pos
      }
      return $ checkOverflow stackGrowth ++
        -- overwrite protection
        protectBlock (zip owvars overWritten) ++
        -- push stuff on stack
        zipWith push [0..] argPos ++
        [  -- set the m_node register and jump
          CStmt $ printf "m_node = (Closure*)(%s);" (emitPos fpos'),
          CStmt $ printf "m_sp += %d;" stackGrowth,
          CStmt "goto *(m_node->info->enter);"
        ]

  Cons c args -> do
    iname <- registerCon c
    xname <- freshLocal' "m_new"
    vals <- mapM (atomPos env) args
    return $ [CStmt $ printf "Word %s;" xname] ++
      [allocClosure xname iname 0 (length vals)] ++
      fillClosure xname (map emitPos vals) ++
      [
        CStmt $ printf "m_node = (Closure *)%s;" xname,
        CStmt $ printf "m_tag = %d;" (P.dataConTag c),
        CStmt "goto L_return_con;"
      ]

  Prim p args -> do
    pos <- mapM (atomPos env) args
    return $ compileRetLit $ emitPrimOp p $ map emitPos pos

  Lit l -> return $ compileRetLit $ emitPos $ Immediate l

  Error s -> do
    estr <- registerError s
    return [CStmt $ printf "fputs(%s, stderr);" estr, CStmt "exit(1);"]

-- compiles a lambda form to the corresponding infotable name
compileLF :: LambdaForm -> CGenM CIdent
compileLF (LambdaForm fvs upd bvs body) = do
  iname <- freshInfo
  lab <- freshLabel "L_lf"

  -- The stack looks like this
  -- [ upd | arg | arg | arg | arg ] end
  --         ^^^  the m_p offset     ^^^ the m_sp offset
  -- so if m_sp - m_p >= number of args, we have enough

  let { entry
    -- if it is a thunk, there can be no partial application.
    | upd && null bvs = [
      CStmt "m_push_upd(m_node);",
      CStmt "m_node->info = &m_it_blackhole;"
    ]
    | upd = error "Impossible: Updatable lambda form with arguments"
    | otherwise = [
      -- fetch the number of applied arguments
      -- CStmt $ printf "if (m_node->applied > %d) m_die(\"corrupt closure\");"
      --   (length bvs),
      CStmt $ printf "const size_t m_need = %d - m_node->applied;"
        (length bvs),

      CStmt "const size_t m_got = m_sp - m_p;",
      CStmt "if (m_got >= m_need)",
      CBlock [ -- if we have enough arguments
        -- Move the already applied arguments back to stack
        CStmt $ printf
          "memcpy(m_stack + m_sp, ((Closure*)m_node)->slots + %d, m_node->applied * sizeof(Word));"
          (length fvs),
        CStmt "m_sp -= m_need;"  -- pop the stack and we are good to go
      ],
      CStmt "else",
      CBlock $ [
        -- we need to update again
        CStmt "if (m_got > 0)",
        CBlock [
          -- create a closure
          CStmt $ printf  -- gc here is fine, the only root is m_node
            "Closure *m_new = m_new_node(&%s, m_node->applied + m_got, %d);"
            iname (length fvs),
          -- Copy the arguments in the correct order
          CStmt $ printf
            "memcpy(m_new->slots, m_node->slots, %d * sizeof(Word));"
            (length fvs),
          CStmt $ printf
            "memcpy(m_new->slots + %d, m_stack + m_p, m_got * sizeof(Word));"
            (length fvs),
          CStmt $ printf
            "memcpy(m_new->slots + %d + m_got, m_node->slots + %d, m_node->applied * sizeof(Word));"
            (length fvs) (length fvs),
          CStmt "m_node = m_new;"
        ]
      ] ++ popUpdate ++ [ -- try again
        CStmt "goto *(m_node->info->enter);"
      ]
    ]
  }

  -- free variables are in m_node->slots[i]
  -- bound variables are on the stack (first variable is highest)
  let env = zip fvs (map InNode [0..]) ++ zip (reverse bvs) (map OnStack [0..])
  -- the body code is easy
  next <- compileEval env body

  registerInfo iname lab
  registerBlock lab (entry ++ next)
  return iname

compileAlts :: [Id] -> Maybe Id -> Maybe Expr -> Alts -> CGenM CLabel
compileAlts fvs bnd def alts = do
  lab <- freshLabel "L_case"
  let recover = CStmt $ printf "m_sp -= %d;" (length fvs)
  dispatch <- case alts of
    AAlts bs -> do
      let env = case bnd of {
        Nothing -> zip fvs (map OnStack [0..]);
        Just b -> (b, Node) : zip fvs (map OnStack [0..])
      }
      branches <- forM bs \(c, vars, rhs) -> do
        let tag = P.dataConTag c
        -- the variables are stored in m_node
        let env' = zip vars (map InNode [0..])
        cont <- compileEval (env' ++ env) rhs
        return $ CStmt (printf "case %d:" tag) : [CBlock cont]
      defBranch <- case def of
        Nothing -> return []
        Just bd -> do
          cont <- compileEval env bd
          return [CStmt "default:", CBlock cont]
      return [
          CStmt "switch (m_tag)",
          CBlock (concat branches ++ defBranch),
          CStmt "m_die(\"no matching case\");"
        ]
    PAlts bs -> do
      let env = case bnd of {
        Nothing -> zip fvs (map OnStack [0..]);
        Just b -> (b, RVal) : zip fvs (map OnStack [0..])
      }
      branches <- forM bs \(p, rhs) -> do
        cont <- compileEval env rhs
        return $ CStmt (printf "case %s:" (caseLabel p)) : [CBlock cont]
      defBranch <- case def of
        Nothing -> return []
        Just bd -> do
          cont <- compileEval env bd
          return [CStmt "default:", CBlock cont]
      return [
          CStmt "switch (m_rval)",
          CBlock (concat branches ++ defBranch),
          CStmt "m_die(\"no matching case\");"
        ]
  registerBlock lab (recover : dispatch)
  return lab

caseLabel :: Literal -> Text
caseLabel = \case
  LitNumber _ n -> show n
  LitChar c -> show (fromEnum c)
  l -> error $ "C: unsupported case literal " ++ P.showPprUnsafe l

compileRetLit :: Text -> CBlock
compileRetLit pos = [
    CStmt $ printf "m_rval = %s;" pos,
    -- It has to be a case frame
    CStmt "goto *(void *)m_stack[--m_sp];"
  ]

------ program

stgToC :: Program -> String
stgToC prog = let
  (refs, st) = runState
    (runReaderT
      (unCGenM (mapM (compileLF . snd) prog)) $ map fst prog)
    initialState
  in renderC refs st prog
  where initialState = CGenState {
    cgBlocks = [
      ("L_blackhole", [CStmt "m_die(\"<<<loop>>>\");"]),
      ("L_external_enter",
        [CStmt "m_die(\"entered an external name that is not part of this program\");"]),
      ("L_ind_enter",
        [CStmt "m_node = (Closure *)m_node->slots[0];",
         CStmt "goto *(m_node->info->enter);"]),
      ("L_return_con", returnCon)
    ],
    cgInfos = [
      InfoDef "m_it_blackhole" "L_blackhole",
      InfoDef "m_it_indirection" "L_ind_enter",
      InfoDef "m_it_external" "L_external_enter"
    ],
    cgCons = [], cgNext = 0, cgErrors = M.empty
  }

renderStmt :: Text -> CStmt -> Text
renderStmt indent = \case
  CStmt s -> indent ++ s ++ "\n"
  CBlock b -> indent ++ "{\n" ++ renderBlock ("  " ++ indent) b ++ indent ++ "}\n"

renderBlock :: Text -> CBlock -> Text
renderBlock = concatMap . renderStmt

cStringLiteral :: String -> String
cStringLiteral s = "\"" ++ concatMap escape s ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape '\n' = "\\n"
    escape '\r' = "\\r"
    escape '\t' = "\\t"
    escape c
      | c >= ' ' && c <= '~' = [c]
      | otherwise = printf "\\%03o" (ord c)

-- takes the names of the infotables, the monad state and the program
renderC :: [CIdent] -> CGenState -> Program -> String
renderC refs st prog = renderBlock "" $
  [CStmt "#include <stdio.h>", CStmt "#include <stdlib.h>"] ++
  -- declare necessary string constants
  [CStmt $ printf "static const char %s[] = %s;" n (cStringLiteral s)
    | (s, n) <- M.toList (cgErrors st)] ++
  -- declare top-level names (because mutual recursion)
  [CStmt $ printf "static Closure %s;" (topName x) | x <- topIds] ++
  [
    CStmt "int main(void)",
    CBlock $ [
      -- Initialize the stack and heap
      CStmt "m_heap = (unsigned char *)malloc((size_t)STG_HEAP_BYTES);",
      CStmt "m_stack = (Word *)malloc((size_t)STG_STACK_FRAMES * sizeof(Word));",
      CStmt "if (!m_heap || !m_stack) m_die(\"out of memory\");"
    ] ++
    [  -- declare infotables
      CStmt $ printf "static InfoTable %s = {&&%s};" name enter |
      InfoDef name enter <- cgInfos st
    ] ++
    -- Toplevels
    [CStmt $ printf "static Closure %s = {&%s, 0, {0}};" (topName x) it
      -- We ignore toplevel free variables
      | (x, it) <- zip topIds refs] ++
    [ -- off we go!
      CStmt $ printf "m_node = &%s;"
        (topName $ fst $ findResult prog),
      CStmt "goto *(m_node->info->enter);"
    ] ++
    concat [[
      CStmt (lab ++ ":"),
      CBlock block
    ] | (lab, block) <- cgBlocks st]
  ]
  where
    topIds = map fst prog

runProgram :: Program -> IO Integer
runProgram = E.runCSource . stgToC

runProgramWith :: (FilePath -> IO ()) -> Program -> IO Integer
runProgramWith inspect = E.runCSourceWith inspect . stgToC
