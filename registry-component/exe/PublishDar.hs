-- | Uploads a DAR to a registry server without a project. A JSON file gives
-- the metadata that the DAR doesn't contain.
module Main (main) where

import Command (activeKeyFingerprint, catchFailures, prepareUpload, readIndexWithIdentityRepository, uploadPackage)
import CommandLine (textArgument)
import Control.Exception (throwIO)
import Control.Monad (void)
import qualified Data.ByteString as ByteString
import Dar (DarFile (..), readDarFile)
import DAR.Inspect (DarInspection (..), DarPackage (..))
import DarUpload (DarUploadError (..), DarUploadMetadata, uploadMetadataForDar)
import Types.RegistryUrl (RegistryUrl, parseRegistryUrl)
import Data.Aeson (eitherDecodeFileStrict)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Environment (readEnvironment, requireDpmBinary)
import IdentityClone (defaultIdentityRepository, syncIdentityRepository)
import IdentityRepository (GittufCheck (..))
import Options.Applicative
import RegistryIndex (syncRegistryIndex)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hSetEncoding, stderr, stdout, utf8)
import Types.Api (PackageFiles (..), UploadMetadataFields (..), UploadPayload (..))
import Types.Shared (SdkVersion, StatedBuildVersions (..), parseSdkVersion)

data Options = Options
  { registryUrl :: RegistryUrl
  , identityRepository :: Text
  , licensePath :: FilePath
  , readmePath :: Maybe FilePath
  , changelogPath :: Maybe FilePath
  , sdkVersion :: SdkVersion
  , damlcVersion :: Maybe SdkVersion
  , darPath :: FilePath
  , metadataPath :: FilePath
  }

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  options <-
    execParser $
      info
        ( ( Options
              <$> option (textArgument parseRegistryUrl) (long "url" <> metavar "URL" <> help "The URL of the registry server")
              <*> strOption
                ( long "identity-repository"
                    <> metavar "URL"
                    <> value defaultIdentityRepository
                    <> showDefault
                    <> help "Git URL of the identities & audits repository"
                )
              <*> strOption (long "license" <> metavar "FILE" <> help "The license file of the package")
              <*> optional (strOption (long "readme" <> metavar "FILE" <> help "The readme file of the package"))
              <*> optional (strOption (long "changelog" <> metavar "FILE" <> help "The changelog of the package"))
              <*> option
                (textArgument parseSdkVersion)
                ( long "sdk-version"
                    <> metavar "VERSION"
                    <> help "The SDK version that the DAR was built with"
                )
              <*> optional (option (textArgument parseSdkVersion) (long "damlc-version" <> metavar "VERSION" <> help "The damlc version that the DAR was built with"))
              <*> strArgument (metavar "DAR")
              <*> strArgument (metavar "METADATA" <> help "The JSON file with the metadata that the DAR does not contain")
          )
            <**> helper
        )
        ( fullDesc
            <> progDesc "Upload a DAR to the registry"
            <> footer
              "METADATA has the fields provider, description, categories, registry-dependencies and, optionally, \
              \source-repository, homepage and audit-policy. \
              \A registry dependency is a package path and a constraint, as in daml.yaml, for example \"acme/lib ^2.0.0\". \
              \Its version is the version in the DAR. \
              \audit-policy is audited, prefer-audited or ignore-audits."
        )
  environment <- readEnvironment
  result <- catchFailures $ do
    metadata <-
      either (throwIO . InvalidMetadataFile options.metadataPath . Text.pack) pure
        =<< eitherDecodeFileStrict @DarUploadMetadata options.metadataPath
    -- dpm sets DPM_BIN_PATH only for the components that it runs.
    dpmBinary <- requireDpmBinary environment
    packageFiles <-
      traverse ByteString.readFile PackageFiles {license = options.licensePath, readme = options.readmePath, changelog = options.changelogPath}
    darFile <- readDarFile dpmBinary options.darPath
    -- Complete the metadata with the registry index, and upload.
    void (syncRegistryIndex environment options.registryUrl)
    void (syncIdentityRepository environment SkipGittuf options.identityRepository)
    index <- readIndexWithIdentityRepository environment options.registryUrl options.identityRepository
    metadataFields <-
      either throwIO pure $
        uploadMetadataForDar
          metadata
          StatedBuildVersions {sdkVersion = Just options.sdkVersion, damlcVersion = options.damlcVersion}
          index
          darFile
    signingKey <- either throwIO pure (activeKeyFingerprint index metadataFields.provider)
    void $ uploadPackage options.registryUrl signingKey signingKey $
      prepareUpload
        metadataFields
        (darFile.darInspection.mainPackage.name, darFile.darInspection.mainPackage.version)
        darFile.darContent
        (DarPayload packageFiles)
  case result of
    Right () -> pure ()
    Left message -> do
      Text.hPutStrLn stderr ("Error: " <> message)
      exitWith (ExitFailure 1)
