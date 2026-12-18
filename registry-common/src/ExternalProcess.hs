-- | Running external programs and reporting their failures.
module ExternalProcess
  ( ProcessError (..)
  , OutputMode (..)
  , requireProgram
  , runProgram
  , nestedDpmEnvironment
  ) where

import Control.Exception (Exception (..), IOException, throwIO, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import System.Directory (findExecutable)
import System.Environment (getEnvironment)
import System.Exit (ExitCode)
import System.IO.Error (isDoesNotExistError)
import System.Process.Typed (ProcessConfig, readProcess, runProcess)

data OutputMode = CaptureOutput | InheritOutput

data ProcessError
  = ProgramNotFound {executable :: Text, purpose :: Text}
  | ProcessFailed {command :: Text, standardOutput :: Text, standardError :: Text}

instance Show ProcessError where
  show = displayException

instance Exception ProcessError where
  displayException = Text.unpack . \case
    ProgramNotFound {executable, purpose} -> executable <> " is not on the PATH; it is needed to " <> purpose
    ProcessFailed {command, standardOutput, standardError} ->
      "`" <> command <> "` failed" <> outputSection "standard output" standardOutput <> outputSection "standard error" standardError

outputSection :: Text -> Text -> Text
outputSection name output =
  if Text.null output then "" else "\n" <> name <> ":\n" <> Text.stripEnd output

requireProgram :: FilePath -> Text -> IO FilePath
requireProgram executable purpose =
  maybe (throwIO ProgramNotFound {executable = Text.pack executable, purpose}) pure =<< findExecutable executable

runProgram
  :: Text
  -> Text
  -> Text
  -> OutputMode
  -> (ExitCode -> Bool)
  -> ProcessConfig stdin stdout stderr
  -> IO (ExitCode, ByteString, ByteString)
runProgram executable command purpose outputMode acceptsExitCode process = do
  result <- try @IOException $ case outputMode of
    CaptureOutput -> do
      (exitCode, standardOutput, standardError) <- readProcess process
      pure (exitCode, LazyByteString.toStrict standardOutput, LazyByteString.toStrict standardError)
    InheritOutput -> do
      exitCode <- runProcess process
      pure (exitCode, mempty, mempty)
  case result of
    Left failure
      | isDoesNotExistError failure -> throwIO ProgramNotFound {executable, purpose}
      | otherwise -> throwIO failure
    Right (exitCode, standardOutput, standardError)
      | acceptsExitCode exitCode -> pure (exitCode, standardOutput, standardError)
      | otherwise ->
          throwIO
            ProcessFailed
              { command
              , standardOutput = decodeUtf8Lenient standardOutput
              , standardError = decodeUtf8Lenient standardError
              }

{- | The environment for running dpm from the plugin: ours, minus the variables
that the dpm running the plugin sets for it.

A child dpm that inherits DPM_RESOLUTION_FILE fails, because it opens that
file with O_EXCL and the parent dpm has already created it. One that inherits
DAML_PACKAGE resolves the parent's package instead of the one in its working
directory.
-}
nestedDpmEnvironment :: IO [(String, String)]
nestedDpmEnvironment =
  filter ((`notElem` ["DPM_RESOLUTION_FILE", "DAML_PACKAGE"]) . fst) <$> getEnvironment
