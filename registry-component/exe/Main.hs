module Main (main) where

import Command (catchFailures, runCommandLine)
import CommandLine (parseCommandLine)
import qualified Data.Text.IO as Text
import Environment (readEnvironment)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (BufferMode (..), hSetBuffering, hSetEncoding, stderr, stdout, utf8)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  -- Line buffering keeps our output in order with dpm's and gpg's when stdout
  -- is a pipe.
  hSetBuffering stdout LineBuffering
  arguments <- getArgs
  case parseCommandLine arguments of
    Left (text, exitCode) -> do
      (if exitCode == ExitSuccess then Text.putStrLn else Text.hPutStrLn stderr) text
      exitWith exitCode
    Right commandLine -> do
      environment <- readEnvironment
      catchFailures (runCommandLine environment commandLine) >>= \case
        Right exitCode -> exitWith exitCode
        Left message -> do
          Text.hPutStrLn stderr ("Error: " <> message)
          exitWith (ExitFailure 1)
