-- | The JSON output of @damlc inspect-dar --json <dar>@.
module DAR.Inspect
  ( DarInspection (..)
  , DarPackage (..)
  , qualifiedPackageId
  , inspectDar
  , InspectError (..)
  ) where

import Data.Aeson (FromJSON (..), eitherDecodeStrict, withObject, (.:))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Control.Exception (Exception (..), try)
import Data.Bifunctor (first)
import ExternalProcess (OutputMode (..), ProcessError (..), nestedDpmEnvironment, runProgram)
import GHC.Generics (Generic)
import System.Exit (ExitCode (..))
import System.FilePath (takeBaseName)
import System.Process.Typed (proc, setEnv)
import Types.Shared (PackageId, PackageName, renderPackageId)

data DarInspection = DarInspection
  { mainPackageId :: PackageId
  , mainPackage :: DarPackage
    -- ^ The package of 'mainPackageId' in 'packages'.
  , packages :: Map PackageId DarPackage
    -- ^ The main package and all its dependencies, by package ID.
  }
  deriving stock (Eq, Show)

instance FromJSON DarInspection where
  parseJSON = withObject "DarInspection" $ \fields -> do
    mainPackageId <- fields .: "main_package_id"
    packages <- fields .: "packages"
    mainPackage <-
      maybe (fail ("the main package " <> Text.unpack (renderPackageId mainPackageId) <> " is not one of the packages")) pure $
        Map.lookup mainPackageId packages
    pure DarInspection {mainPackageId, mainPackage, packages}

-- | One DALF in the DAR.
data DarPackage = DarPackage
  { name :: PackageName
    -- ^ The package name in the DALF metadata.
  , version :: Text
    -- ^ The package version in the DALF metadata.
  , path :: FilePath
    -- ^ Path of the DALF in the zip archive.
  }
  deriving stock (Eq, Show, Generic)

-- | The file name of the DALF without @.dalf@, as audit reports show it.
qualifiedPackageId :: DarPackage -> Text
qualifiedPackageId darPackage = Text.pack (takeBaseName darPackage.path)

instance FromJSON DarPackage

data InspectError
  = DamlcFailed ProcessError
  | UnexpectedOutput Text
  -- ^ The output does not decode as a 'DarInspection'.

instance Show InspectError where
  show = displayException

instance Exception InspectError where
  displayException = Text.unpack . \case
    DamlcFailed failure -> Text.pack (displayException failure)
    UnexpectedOutput decodeError -> "dpm damlc inspect-dar printed output that does not decode: " <> decodeError

inspectDar
  :: FilePath
  -- ^ The dpm binary.
  -> FilePath
  -- ^ The DAR.
  -> IO (Either InspectError DarInspection)
inspectDar dpmPath darPath = do
  environment <- nestedDpmEnvironment
  damlcOutput <- try (runProgram "dpm" "dpm damlc inspect-dar" "read the DAR" CaptureOutput (== ExitSuccess) (setEnv environment (proc dpmPath ["damlc", "inspect-dar", "--json", darPath])))
  pure $ do
    (_, output, _) <- first DamlcFailed damlcOutput
    first (UnexpectedOutput . Text.pack) (eitherDecodeStrict output)
