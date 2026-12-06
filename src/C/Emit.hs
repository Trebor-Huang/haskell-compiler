module C.Emit where
-- Ugly plumbing to get the tests working

import Control.Exception (SomeException, try)
import Control.Monad (unless)
import Data.Char (isSpace)
import System.Directory (removeFile)
import System.Exit (ExitCode (..))
import System.IO (hClose, hPutStr, openTempFile)
import System.Process (readProcessWithExitCode)
import Paths_STG

writeCSource :: String -> IO FilePath
writeCSource src = do
  (path, h) <- openTempFile "/tmp" "stg-generated-.c"
  hPutStr h src
  hClose h
  return path

gccCompile :: FilePath -> IO FilePath
gccCompile cfile = do
  let exe = cfile ++ ".exe"  -- idk is this required on windows?
  hdr <- getDataFileName "RTS/RTS.h"
  rts <- getDataFileName "RTS/RTS.c"
  (code, out, err) <- readProcessWithExitCode "gcc" [
      "-std=gnu11",
      -- "-O0",
      "-O2",
      "-w",
      "-include", hdr,
      "-o", exe,
      rts, cfile
    ] ""
  unless (code == ExitSuccess) $
    error $ "gcc failed (" ++ show code ++ ")\n" ++ out ++ err
  return exe

runExecutable :: FilePath -> IO Integer
runExecutable exe = do
  (code, out, err) <- readProcessWithExitCode exe [] ""
  unless (code == ExitSuccess) $
    error $ "generated program failed (" ++ show code ++ ")\n" ++ out ++ err
  let txt = dropWhile isSpace (reverse (dropWhile isSpace (reverse out)))
  case reads txt of
    [(n, "")] -> return n
    _ -> error $
      "generated program did not print an integer: " ++ show out ++
      (if null err then "" else "\nstderr: " ++ err)

runCSource :: String -> IO Integer
runCSource = runCSourceWith (const (return ()))

runCSourceWith :: (FilePath -> IO ()) -> String -> IO Integer
runCSourceWith inspect src = do
  cfile <- writeCSource src
  let cleanup = mapM_ removeIfExists [cfile, cfile ++ ".exe"]
  r <- (do
    inspect cfile
    exe <- gccCompile cfile
    runExecutable exe) `onError` cleanup
  cleanup
  return r
  where
    removeIfExists p = do
      _ <- try (removeFile p) :: IO (Either SomeException ())
      return ()
    onError action handler = do
      x <- try action
      case x of
        Left (e :: SomeException) -> handler >> ioError (userError (show e))
        Right v -> return v
