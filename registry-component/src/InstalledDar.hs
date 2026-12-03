-- | Verification of registry DARs in dpm's cache against the publisher
-- identities and revocations in the identity repository.
module InstalledDar
  ( InstalledDarVerificationError (..)
  , verifyInstalledDars
  , renderInstalledDarVerificationError
  ) where

import Control.Exception (Exception (..), tryJust)
import Control.Monad (guard, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT, throwE)
import Audit (renderAuditDate)
import DAR.Inspect (DarInspection (..), DarPackage (..))
import DamlYaml (DamlYaml)
import Dar (DarFile (..), readDarFile)
import qualified Data.ByteString as ByteString
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import DarYaml (DarYaml (..), decodeDarYaml)
import Environment (Environment (..))
import PublisherSignature
import Resolve (ResolveError, readPinnedDependencies)
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError)
import Types.Identity
import Types.Index
import Types.Shared

data InstalledDarVerificationError
  = InstalledDarPinningError {resolveError :: ResolveError}
  | InstalledDarVersionMissing {dependency :: RegistryDependency}
  | InstalledDarReferenceInvalid {dependency :: RegistryDependency, problem :: Text}
  | InstalledDarProviderMissing {dependency :: RegistryDependency}
  | InstalledDarFilesMissing {dependency :: RegistryDependency, missingPath :: FilePath}
  | InstalledDarYamlInvalid {dependency :: RegistryDependency, problem :: Text}
  | InstalledDarSignatureRejected {dependency :: RegistryDependency, signatureError :: PublisherSignatureError}
  | InstalledDarPackageMismatch {dependency :: RegistryDependency, mainPackage :: DarPackage}

instance Show InstalledDarVerificationError where
  show = displayException

instance Exception InstalledDarVerificationError where
  displayException = Text.unpack . renderInstalledDarVerificationError

verifyInstalledDars
  :: Environment
  -> FilePath
  -> Index
  -> DamlYaml
  -> Map IdentityName Identity
  -> IO (Either InstalledDarVerificationError ())
verifyInstalledDars environment dpmBinary index damlYaml identities = runExceptT $ do
  dependencies <- either (throwE . InstalledDarPinningError) pure (readPinnedDependencies index damlYaml)
  for_ dependencies $ \dependency -> do
    packageVersion <-
      maybe (throwE (InstalledDarVersionMissing dependency)) pure $
        lookupIndexVersion dependency.path dependency.pinnedVersion (indexEntries index)
    manifestDigest <- either (throwE . InstalledDarReferenceInvalid dependency) pure (manifestDigestOf packageVersion.ociReference)
    identity <- maybe (throwE (InstalledDarProviderMissing dependency)) pure (Map.lookup dependency.path.provider identities)
    let artifactDirectory = installedArtifactDirectory environment manifestDigest
        readInstalledFile path =
          either (\_ -> throwE (InstalledDarFilesMissing dependency path)) pure
            =<< liftIO (tryJust (guard . isDoesNotExistError) (ByteString.readFile path))
    darYaml <- either (throwE . InstalledDarYamlInvalid dependency) pure . decodeDarYaml =<< readInstalledFile (artifactDirectory </> "dar.yaml")
    let darPath = artifactDirectory </> darYaml.darPath
    darContent <- readInstalledFile darPath
    signature <- ArmoredSignature . decodeUtf8Lenient <$> readInstalledFile (darPath <> ".asc")
    verification <- liftIO (verifyHistoricalPublisherSignature identity signature darContent)
    _ <- either (throwE . InstalledDarSignatureRejected dependency) pure verification
    darFile <- liftIO (readDarFile dpmBinary darPath)
    let mainPackage = darFile.darInspection.mainPackage
    when (mainPackage.name /= dependency.path.packageName || mainPackage.version /= renderVersionNumber dependency.pinnedVersion) $
      throwE (InstalledDarPackageMismatch dependency mainPackage)

manifestDigestOf :: OciReference -> Either Text Sha256
manifestDigestOf reference =
  case Text.breakOnEnd "@" reference of
    ("", _) -> Left ("the OCI reference " <> reference <> " does not contain a manifest digest")
    (_, digest) -> parseSha256 digest

-- | The directory of an artifact in dpm's cache, as dpm's CachePathForDar
-- names it.
installedArtifactDirectory :: Environment -> Sha256 -> FilePath
installedArtifactDirectory environment (Sha256 digest) =
  environment.dpmHome </> "cache" </> "dars" </> "sha256" </> Text.unpack (Text.drop (Text.length "sha256:") digest)


renderInstalledDarVerificationError :: InstalledDarVerificationError -> Text
renderInstalledDarVerificationError = \case
  InstalledDarPinningError resolveError -> Text.pack (displayException resolveError)
  InstalledDarVersionMissing dependency -> "the registry index does not have " <> dependencyText dependency
  InstalledDarReferenceInvalid dependency problem -> dependencyText dependency <> ": " <> problem
  InstalledDarProviderMissing dependency -> "the identities & audits repository does not have the provider " <> renderIdentityName dependency.path.provider <> " for " <> dependencyText dependency
  InstalledDarFilesMissing {missingPath} -> "the installed DAR artifact does not have " <> Text.pack missingPath <> "\n  run `dpm install package` before verifying the registry dependencies"
  InstalledDarYamlInvalid dependency problem -> dependencyText dependency <> ": the dar.yaml of the installed DAR: " <> problem
  InstalledDarSignatureRejected dependency PublisherKeyNotAllowed {revokedKey = IdentityKey {fingerprint = Fingerprint fingerprint}, revocation} ->
    Text.intercalate "\n" $
      [ dependencyText dependency
          <> " is signed with a key that "
          <> renderIdentityName dependency.path.provider
          <> " revoked as "
          <> renderRevocationReason revocation.reason
      , "  key "
          <> fingerprint
          <> ", revoked on "
          <> renderAuditDate revocation.revokedAt
          <> if Text.null revocation.note then "" else ": " <> revocation.note
      ]
        <> ["  builds that used this DAR may be affected too" | revokesEveryAudit revocation.reason]
  InstalledDarSignatureRejected dependency signatureError ->
    dependencyText dependency <> ": " <> renderPublisherSignatureError dependency.path.provider signatureError
  InstalledDarPackageMismatch dependency mainPackage ->
    dependencyText dependency
      <> " has the main package "
      <> renderPackageName mainPackage.name
      <> " "
      <> mainPackage.version
      <> " in the installed DAR"

dependencyText :: RegistryDependency -> Text
dependencyText dependency = renderPackageVersion dependency.path dependency.pinnedVersion
