-- | Routes from the OCI Distribution Specification v1.1
-- (https://github.com/opencontainers/distribution-spec), limited to the routes
-- that an artifact push and the download of a DAR use.
module Oci.Distribution
  ( RepositoryName (..)
  , DistributionApi
  , BlobDownloadError (..)
  , renderBlobDownloadError
  , fetchVerifiedBlob
  , ManifestDigestError (..)
  , renderManifestDigestError
  , validateManifestDigest
  ) where

import Data.Aeson (encode)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as LazyByteString
import Data.Int (Int64)
import Data.List (intersperse)
import Data.Proxy (Proxy (..))
import Data.String (IsString, fromString)
import Data.Text (Text)
import qualified Data.Text as Text
import Oci.Image (Digest, Manifest, MediaType (..), manifestMediaType, sha256Of)
import Servant.API
import Servant.Client (ClientEnv, ClientError)
import qualified Servant.Client.Streaming as Streaming
import qualified Servant.Types.SourceT as SourceT
import Types.Shared (renderSha256)

-- | A repository name, for example @dars/example-provider/example-base@. The
-- URL path contains the name with its @/@ separators. The encoding of 'Text'
-- in a 'Capture' changes each @/@ to @%2F@, and zot then answers 405, so
-- 'toEncodedUrlPiece' encodes each component and keeps the separators.
newtype RepositoryName = RepositoryName Text
  deriving stock (Eq, Ord, Show)
  deriving newtype (IsString)

instance ToHttpApiData RepositoryName where
  toUrlPiece (RepositoryName name) = name
  toEncodedUrlPiece (RepositoryName name) =
    mconcat (intersperse (Builder.char7 '/') (map toEncodedUrlPiece (Text.splitOn "/" name)))

data ImageManifestJson

instance Accept ImageManifestJson where
  contentType _ = fromString (Text.unpack mediaType)
    where
      MediaType mediaType = manifestMediaType

instance MimeRender ImageManifestJson Manifest where
  mimeRender _ = encode

-- | The empty path segment @""@ after @"uploads"@ gives the trailing slash
-- that the specification requires. Without it, zot replies 405.
type DistributionApi =
       -- The registry checks the content against the digest.
       "v2" :> Capture "name" RepositoryName :> "blobs" :> "uploads" :> ""
         :> QueryParam' '[Required, Strict] "digest" Digest
         :> ReqBody '[OctetStream] ByteString
         :> PostCreated '[JSON] NoContent
       -- The reference is a tag or a digest.
  :<|> "v2" :> Capture "name" RepositoryName :> "manifests" :> Capture "reference" Text
         :> ReqBody '[ImageManifestJson] Manifest
         :> PutCreated '[JSON] (Headers '[Header "Docker-Content-Digest" Digest] NoContent)
  :<|> "v2" :> Capture "name" RepositoryName :> "blobs" :> Capture "digest" Digest
         :> StreamGet NoFraming OctetStream (SourceIO ByteString)

fetchBlobStream :: RepositoryName -> Digest -> Streaming.ClientM (SourceIO ByteString)
_ :<|> _ :<|> fetchBlobStream = Streaming.client (Proxy @DistributionApi)

data BlobDownloadError
  = BlobDownloadFailed ClientError
  | BlobDownloadStreamError String
  | BlobDownloadTooLarge Int64
  | BlobDownloadDigestMismatch {expectedDigest :: Digest, actualDigest :: Digest}

renderBlobDownloadError :: BlobDownloadError -> Text
renderBlobDownloadError = \case
  BlobDownloadFailed clientError -> Text.pack (show clientError)
  BlobDownloadStreamError problem -> Text.pack problem
  BlobDownloadTooLarge maxSize -> "the response exceeds the limit of " <> Text.pack (show maxSize) <> " bytes"
  BlobDownloadDigestMismatch {expectedDigest, actualDigest} ->
    "the expected digest is " <> renderSha256 expectedDigest <> ", but the response has " <> renderSha256 actualDigest

-- | Downloads a blob with a streaming, bounded reader and returns its content
-- only when its SHA-256 matches the requested digest.
fetchVerifiedBlob :: ClientEnv -> RepositoryName -> Digest -> Int64 -> IO (Either BlobDownloadError ByteString)
fetchVerifiedBlob environment repository expectedDigest maxSize =
  Streaming.withClientM (fetchBlobStream repository expectedDigest) environment $ \case
    Left clientError -> pure (Left (BlobDownloadFailed clientError))
    Right source -> do
      body <- readLimitedBody maxSize source
      pure $ case body of
        Left failure -> Left failure
        Right content
          | sha256Of content == expectedDigest -> Right content
          | otherwise -> Left BlobDownloadDigestMismatch {expectedDigest, actualDigest = sha256Of content}

readLimitedBody :: Int64 -> SourceIO ByteString -> IO (Either BlobDownloadError ByteString)
readLimitedBody maxSize source = SourceT.unSourceT source (go 0 mempty)
  where
    go size contentBuilder = \case
      SourceT.Stop -> pure (Right (LazyByteString.toStrict (Builder.toLazyByteString contentBuilder)))
      SourceT.Error problem -> pure (Left (BlobDownloadStreamError problem))
      SourceT.Skip step -> go size contentBuilder step
      SourceT.Effect action -> action >>= go size contentBuilder
      SourceT.Yield chunk step ->
        let newSize = size + fromIntegral (ByteString.length chunk)
         in if newSize > maxSize
              then pure (Left (BlobDownloadTooLarge maxSize))
              else go newSize (contentBuilder <> Builder.byteString chunk) step

data ManifestDigestError
  = MissingManifestDigest
  | ManifestDigestMismatch {expectedDigest :: Digest, actualDigest :: Digest}

renderManifestDigestError :: ManifestDigestError -> Text
renderManifestDigestError = \case
  MissingManifestDigest -> "the OCI registry did not send a Docker-Content-Digest header"
  ManifestDigestMismatch {expectedDigest, actualDigest} ->
    "the OCI registry returned " <> renderSha256 actualDigest <> " for the manifest, but the pushed manifest has " <> renderSha256 expectedDigest

-- | Accepts a manifest response digest only when it covers the exact JSON of
-- the pushed manifest.
validateManifestDigest :: Manifest -> Maybe Digest -> Either ManifestDigestError Digest
validateManifestDigest manifest responseDigest =
  case responseDigest of
    Nothing -> Left MissingManifestDigest
    Just actualDigest
      | actualDigest == expectedDigest -> Right expectedDigest
      | otherwise -> Left ManifestDigestMismatch {expectedDigest, actualDigest}
  where
    expectedDigest = sha256Of (LazyByteString.toStrict (encode manifest))
