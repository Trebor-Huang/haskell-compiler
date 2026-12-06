module Main where

import GHC
import GHC.Driver.Session (gopt_unset, updOptLevel)
import GHC.Paths (libdir)
import Control.Monad (forM_, unless)
import Control.Monad.IO.Class (liftIO)
import System.Directory (listDirectory)
import Data.List (isSuffixOf, sort)
import Unsafe.Coerce (unsafeCoerce)

import qualified C.Compile as C
import qualified Core.Eval
import qualified STG.Compile
import qualified STG.Eval
import qualified STG.Machine

main :: IO ()
main = do
  files <- sort . filter (".hs" `isSuffixOf`) <$> listDirectory "./test-src"
  forM_ files $ \f -> runGhc (Just libdir) $ do
    df <- getSessionDynFlags
    let df' = gopt_unset df {
      ghcLink = LinkInMemory,
      backend = interpreterBackend
    } Opt_ExternalInterpreter
    setSessionDynFlags $ updOptLevel 0 df'
    runCase f ("./test-src/" ++ f)
  putStrLn "All tests passed"

-- Uses GHC to compute the real result
ghcGroundTruth :: String -> FilePath -> Ghc Integer
ghcGroundTruth name path = do
  target <- guessTarget path Nothing Nothing
  setTargets [target]
  _ <- load LoadAllTargets
  setContext [IIModule (mkModuleName name)]
  hv <- compileExpr "result"
  return $ fromIntegral (unsafeCoerce hv :: Int)

runCase :: String -> FilePath -> Ghc ()
runCase name path = do
  core <- compileToCoreSimplified path
  expected <- ghcGroundTruth (dropSuffix name) path
  prog <- liftIO $ STG.Compile.coreToSTG (cm_binds core)
  coreR <- liftIO $ Core.Eval.evalProg (cm_binds core)
  stgR <- liftIO $ STG.Eval.evalProg prog
  machineR <- liftIO $ STG.Machine.evalProg prog
  cR <- liftIO $ C.runProgram prog
  liftIO $ do
    let results = [("Core", coreR), ("STG", stgR), ("STG machine", machineR), ("C", cR)]
        bad = [(n, r) | (n, r) <- results, r /= expected]
    unless (null bad) $
      error $ name ++ ": evaluator results differ from GHC! " ++
        show results ++ " /= " ++ show expected
    putStrLn $ name ++ ": " ++ show expected

dropSuffix :: String -> String
dropSuffix = reverse . drop 3 . reverse

