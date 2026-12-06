module Main where

import GHC
import GHC.Paths
import GHC.Plugins
import System.Environment (getArgs)
import qualified GHC.Data.EnumSet as ES

import qualified C.Compile as C
import qualified STG.Compile
import qualified STG.Eval
import qualified STG.Machine

main :: IO ()
main = do
  args <- getArgs
  let src = head args
  runGhc (Just libdir) $ do
    df <- getSessionDynFlags
    setSessionDynFlags df {
      ghcLink = NoLink,
      backend = noBackend,
      dumpFlags = ES.insert Opt_D_ppr_debug $ dumpFlags df
    }
    m <- compileToCoreSimplified src
    liftIO $ putStrLn "======= Core Program ======="
    liftIO $ putStrLn (showPpr df m)

    p <- liftIO $ STG.Compile.coreToSTG (cm_binds m)
    r1 <- liftIO $ STG.Eval.evalProg p
    liftIO $ putStrLn $ "Interpreter: " ++ show r1
    r2 <- liftIO $ STG.Machine.evalProg p
    liftIO $ putStrLn $ "Machine: " ++ show r2
    r3 <- liftIO $ C.runProgramWith (\f -> readFile f >>= writeFile "tmp.c") p
    liftIO $ putStrLn $ "C Result: " ++ show r3
