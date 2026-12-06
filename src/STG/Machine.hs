module STG.Machine where

import qualified GHC.Plugins as P
import GHC.Plugins (Id, DataCon, Literal)

import Data.IORef
import Control.Monad
import Data.Bifunctor

import STG
import Utils

evalProg :: Program -> IO Integer
evalProg = evalProgWith (const (return ()))

evalProgWith :: (Machine -> IO ()) -> Program -> IO Integer
evalProgWith pp prog = initial prog >>= go
  where
    go :: Token -> IO Integer
    go (genv, rm) = do
      m <- readIORef rm
      pp m
      case m of
        Machine (ReturnCon _ args) [] -> case args of
          [VLit (VInt n)] -> return n
          _ -> error "Return type is incorrect"
        _ -> step (genv, rm) >> go (genv, rm)


type Token = (GlobalEnv, IORef Machine)
data Machine = Machine {
  code :: !Code,
  stack :: ![Cont]
}

data Value = VAddr !Addr | VLit !Literal

expectAddr :: Value -> Addr
expectAddr (VAddr r) = r
expectAddr _ = error "Expected closure"

expectLit :: Value -> Literal
expectLit (VLit l) = l
expectLit _ = error "Expected literal"

type Addr = IORef Closure  -- with heap implicit in IO monad

type GlobalEnv = [(Id, Addr)]
type LocalEnv = [(Id, Value)]

data Code
  = Eval Expr LocalEnv
  | Enter !Addr
  | ReturnCon !DataCon [Value]
  | ReturnLit !Literal

data Cont
  = CCase (Maybe Id) (Maybe Expr) Alts LocalEnv
  | CUpd !Addr
  | CArg !Value

-- Take arguments on stack.
-- But there might not be enough arguments, in which case
-- we finished the current job and the result is a partial application.
-- So either
--  - an update continuation is on the stack (since the case split continuation
--      is not well-typed) and we can continue evaluation
--  - or the entire program actually just evaluates to a function, which we
--      don't support or condone
takeArgs :: [Id] -> [Cont] -> ([(Id, Value)], Maybe (Addr, [Id]), [Cont])
takeArgs [] cts = ([], Nothing, cts)
takeArgs args (CUpd a:cts) = ([], Just (a, args), cts)
takeArgs (arg:args) (CArg v:cts) =
  let (env, m, cts') = takeArgs args cts in
    ((arg,v):env, m, cts')
takeArgs _ _ = error "Corrupted stack frame"

data Closure = Closure {
  cllf :: LambdaForm,
  clenv :: [Value]
}

val :: GlobalEnv -> LocalEnv -> Atom -> Value
val genv lenv = \case
  ALit l -> VLit l
  AVar v
    | Just r <- lookup v lenv -> r
    | Just r <- lookup v genv -> VAddr r
    | otherwise -> error
      $ "STG: Unrecognized variable " ++ P.showPprUnsafe v
      ++ "\nGlobals: " ++ P.showPprUnsafe (map fst genv)
      ++ "\nLocals: " ++ P.showPprUnsafe (map fst lenv)

storeLetRec :: [Binding] -> IO [(Id, Addr)]
storeLetRec (unzip -> (vars, bodies)) = do
  addrs <- forM vars $ const $ newIORef Closure {}
  let env = zip vars addrs
  forM_ (zip addrs bodies) \(r, p) -> do
    let refs = map (val env [] . AVar) (lffv p)
    writeIORef r Closure {
      cllf = p,
      clenv = refs
    }
  return env

initial :: Program -> IO Token
initial prog = do
  addrs <- storeLetRec prog
  let (result, _) = findResult addrs
  machine <- newIORef Machine {
    code = Eval (App result []) [],
    stack = []
  }
  return (addrs, machine)

step :: Token -> IO ()
step (genv, rm) = do
  m <- readIORef rm
  case code m of
    Eval (App f rs) lenv -> case val genv lenv (AVar f) of
      VAddr a -> writeIORef rm m {
        code = Enter a,
        stack = map (CArg . val genv lenv) rs ++ stack m
      }
      VLit l -> if null rs then
        writeIORef rm m {
          code = ReturnLit l
        }
        else error "Applying to literal"
    Eval (Let (x, lf) expr) lenv -> do
      r <- newIORef Closure {
        cllf = lf,
        clenv = map (val [] lenv . AVar) (lffv lf)
      }
      writeIORef rm m {
        code = Eval expr ((x, VAddr r) : lenv)
      }
    Eval (LetRec bds expr) lenv -> do
      addrs <- storeLetRec bds
      let lenv' = map (second VAddr) addrs
      writeIORef rm m {
        code = Eval expr (lenv' ++ lenv)
      }
    Eval (Case expr mbd fvs def alts) lenv -> do
      writeIORef rm m {
        code = Eval expr lenv,
        stack = CCase mbd def alts
          (zip fvs $ map (val [] lenv . AVar) fvs) : stack m
      }
    Eval (Cons c args) lenv -> do
      writeIORef rm m {
        code = ReturnCon c (map (val genv lenv) args)
      }
    Eval (Prim p args) lenv -> do
      writeIORef rm m {
        code = ReturnLit $ evalPrimOpLit p $
          map (expectLit . val genv lenv) args
      }
    Eval (Lit l) _ ->
      writeIORef rm m {
        code = ReturnLit l
      }
    Eval (Error s) _ -> error s
    Enter r -> do
      Closure lf env <- readIORef r
      -- This is the time to blackhole r
      if updatable lf then  -- lfbv must be empty
        writeIORef rm m {
          code = Eval (lfbody lf) (zip (lffv lf) env),
          stack = CUpd r : stack m
        }
      else case takeArgs (lfbv lf) (stack m) of
        (va, Nothing, cts) ->  -- enough arguments
          writeIORef rm m {
            code = Eval (lfbody lf) (va ++ zip (lffv lf) env),
            stack = cts
          }
        (va, Just (a, vs), cts) -> do
          writeIORef a Closure {
            -- move the filled arguments into lffv / the closure environment
            cllf = lf {
              lffv = map fst va ++ lffv lf,
              updatable = False,
              lfbv = vs
            },
            clenv = map snd va ++ env
          }
          writeIORef rm m {
            -- retry with the update frame pulled out
            stack = map (CArg . snd) va ++ cts
          }
    ReturnCon c args -> case stack m of
      [] -> error "I'm done, help me out!"
      CCase mbd def (AAlts branches) env:rs -> do
        env' <- case mbd of
          Nothing -> return env
          Just v -> do
            a <- newIORef Closure {
              cllf = mkStdCons c (length args),
              clenv = args
            }
            return ((v,VAddr a):env)
        code' <- case [(vars, body) | (c', vars, body) <- branches, c == c'] of
          (vars,body):_ -> return $ Eval body (zip vars args ++ env')
          [] -> case def of
            Nothing -> error "No good branch"
            Just body -> return $ Eval body env'
        writeIORef rm m {
          code = code',
          stack = rs
        }
      CUpd a:rs -> do
        writeIORef a Closure {
          cllf = mkStdCons c (length args),
          clenv = args
        }
        writeIORef rm m {
          stack = rs -- note code is unchanged
        }
      _ -> error "Corrupted stack frame"
    ReturnLit l -> case stack m of
      [] -> error "I'm done, help me out!"
      -- we can't reach an update here because literals are unboxed
      CCase mbd def (PAlts branches) env:rs -> do
        let env' = case mbd of
              Nothing -> env
              Just v -> (v,VLit l):env
        let code' = case [body | (l', body) <- branches, l == l'] of
              body:_ -> Eval body env'
              [] -> case def of
                Nothing -> error "No good branches"
                Just body -> Eval body env'
        writeIORef rm m {
          code = code',
          stack = rs
        }
      _ -> error "Corrupted stack frame"
