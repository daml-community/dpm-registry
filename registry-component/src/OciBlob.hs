-- | Reads the DAR blob of a package version from the OCI registry.
module OciBlob
  ( BlobError (..)
  , fetchDar
  ) where

import Control.Exception (Exception (..))
import DAR.Artifact (darRepositoryName)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as Text
import Network.HTTP.Client (Manager)
import Oci.Distribution (BlobDownloadError (..), RepositoryName (..), fetchVerifiedBlob, renderBlobDownloadError)
import Oci.Image (Digest)
import RegistryIndex (renderClientError)
import Servant.Client (mkClientEnv)
import Servant.Client.Core (BaseUrl (..), showBaseUrl)
import Types.Index (OciRegistry (..), PackagePath, PackageVersion (..), renderPackagePath)
import Types.Shared (DarDigest (..), renderSha256, renderVersionNumber)

data BlobError
  = OciRequestFailed {packageVersion :: Text, reason :: Text}
  | BlobDigestMismatch {packageVersion :: Text, layerDigest :: Digest, servedDigest :: Digest}
  deriving stock (Eq)

instance Show BlobError where
  show = displayException

instance Exception BlobError where
  displayException = Text.unpack . \case
    OciRequestFailed {packageVersion, reason} ->
      "cannot download the DAR of " <> packageVersion <> ": " <> reason
    BlobDigestMismatch {packageVersion, layerDigest, servedDigest} ->
      "the OCI registry served bytes for "
        <> packageVersion
        <> " that do not hash to the digest of the layer: the layer digest is "
        <> renderSha256 layerDigest
        <> " and the bytes have the digest "
        <> renderSha256 servedDigest

-- | The largest DAR that 'fetchDar' downloads.
maxBlobSize :: Int64
maxBlobSize = 100 * 1024 * 1024

-- | Downloads the DAR of an index entry. fetchVerifiedBlob reads the response
-- under a size limit and rejects bytes that don't hash to the entry's
-- dar-digest.
fetchDar :: Manager -> OciRegistry -> PackagePath -> PackageVersion -> IO (Either BlobError ByteString)
fetchDar manager ociRegistry packagePath entry =
  first downloadFailure
    <$> fetchVerifiedBlob (mkClientEnv manager baseUrl) repository darDigest maxBlobSize
  where
    DarDigest darDigest = entry.darDigest
    repository@(RepositoryName repositoryName) = darRepositoryName packagePath
    packageVersion = renderPackagePath packagePath <> " " <> renderVersionNumber entry.version
    baseUrl = BaseUrl ociRegistry.scheme (Text.unpack ociRegistry.host) (fromIntegral ociRegistry.port) ""
    registryUrl = Text.pack (showBaseUrl baseUrl)
    methodAndUrl = "GET " <> registryUrl <> "/v2/" <> repositoryName <> "/blobs/" <> renderSha256 darDigest
    downloadFailure = \case
      BlobDownloadFailed clientError ->
        OciRequestFailed {packageVersion, reason = renderClientError ("the OCI registry at " <> registryUrl) methodAndUrl clientError}
      BlobDownloadDigestMismatch {expectedDigest, actualDigest} ->
        BlobDigestMismatch {packageVersion, layerDigest = expectedDigest, servedDigest = actualDigest}
      failure -> OciRequestFailed {packageVersion, reason = methodAndUrl <> ": " <> renderBlobDownloadError failure}
