-- | The environment that dpm gives a component, and the locations in the dpm
-- home directory.
module Environment
  ( Environment (..)
  , readEnvironment
  , EnvironmentError (..)
  , requireProjectDirectory
  , requireDpmBinary
  , cacheDirectory
  , hashedName
  , defaultComponentRegistry
  ) where

import Control.Exception (Exception (..), throwIO)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import ExternalProcess (requireProgram)
import Oci.Image (sha256Hexadecimal)
import System.Directory (Permissions (executable), doesFileExist, getAppUserDataDirectory, getPermissions)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

data Environment = Environment
  { projectDirectory :: Maybe FilePath
    -- ^ @DAML_PACKAGE@, the directory of the daml.yaml of the project. dpm
    -- does not set it outside of a project.
  , dpmBinary :: Maybe FilePath
    -- ^ @DPM_BIN_PATH@, the dpm binary that runs the component.
  , dpmHome :: FilePath
    -- ^ @DPM_HOME@, or dpm's default: @~/.dpm@, and @%APPDATA%\\dpm@ on
    -- Windows. dpm passes @DPM_HOME@ to a component only when the user sets
    -- it, so we repeat dpm's default.
  , componentRegistry :: Text
    -- ^ @DPM_REGISTRY@, or the default of dpm: the OCI registry that dpm
    -- downloads components such as @damlc:3.5.2@ from.
  , noColor :: Bool
  }

-- | The environment of this process. A variable that is empty counts as not
-- set.
readEnvironment :: IO Environment
readEnvironment = do
  projectDirectory <- variable "DAML_PACKAGE"
  dpmBinary <- variable "DPM_BIN_PATH"
  dpmHome <- maybe (getAppUserDataDirectory "dpm") pure =<< variable "DPM_HOME"
  componentRegistry <- maybe defaultComponentRegistry Text.pack <$> variable "DPM_REGISTRY"
  noColor <- isJust <$> variable "NO_COLOR"
  pure Environment {projectDirectory, dpmBinary, dpmHome, componentRegistry, noColor}
  where
    variable name = (\value -> if value == Just "" then Nothing else value) <$> lookupEnv name

newtype EnvironmentError = MissingVariable Text

instance Show EnvironmentError where
  show = displayException

instance Exception EnvironmentError where
  displayException = Text.unpack . \(MissingVariable variable) ->
    variable <> " is not set\n  run this command through `dpm registry`"

defaultComponentRegistry :: Text
defaultComponentRegistry = "europe-docker.pkg.dev/da-images/public"

requireProjectDirectory :: Environment -> IO FilePath
requireProjectDirectory environment =
  maybe (throwIO (MissingVariable "DAML_PACKAGE")) pure environment.projectDirectory

-- | DPM_BIN_PATH, or dpm on the PATH when DPM_BIN_PATH isn't an executable
-- file, because dpm can set a DPM_BIN_PATH that doesn't exist.
requireDpmBinary :: Environment -> IO FilePath
requireDpmBinary environment =
  case environment.dpmBinary of
    Just dpmBinary -> do
      fileExists <- doesFileExist dpmBinary
      isExecutable <- if fileExists then executable <$> getPermissions dpmBinary else pure False
      if isExecutable then pure dpmBinary else dpmOnPath
    Nothing -> dpmOnPath
  where
    dpmOnPath = requireProgram "dpm" "run dpm commands"

-- | The directory of the files that the component keeps between runs.
cacheDirectory :: Environment -> FilePath
cacheDirectory environment = environment.dpmHome </> "cache" </> "dpm-registry"

-- | The first 16 hexadecimal characters of the SHA-256 of a text. The name of
-- a cache directory has it, so that two URLs give two directories.
hashedName :: Text -> String
hashedName text = take 16 (Text.unpack (sha256Hexadecimal (encodeUtf8 text)))
